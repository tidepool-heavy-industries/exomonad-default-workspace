{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- | Run the installed handler and decode its result on the resident machine.
-- The inspection and the receipt envelope are fixtures. No live context changes.
module Project.JigSlotChecks (examples) where

import Control.Monad.Freer (Eff, Member, interpret, run)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Project.FileChecks (envelope, item)
import qualified Project.Jig as Jig
import qualified Project.Slots as S
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Aeson.Value (Value (..), encodeValue, object, (.=))
import qualified Tidepool.Agent.Contract as A
import qualified Tidepool.Check as Check
import qualified Tidepool.Effects.Core as C

-- The same exchange contains a reasoning part and a second tool result.
-- Accept only a single replacement with the exact version of the first result.
context :: Text -> Text -> Text -> C.ContextReadWrite a -> Eff effects a
context original current sibling op = case op of
  C.GetContextWith -> pure $ C.ContextInspection
    (C.ContextDocument [C.Native ref C.CompletedExchange "exchange" False
      [C.ContextVisibleText ref reasoning "reasoning" True True,
       C.ContextVisibleText ref C.ToolResultText current True True,
       C.ContextVisibleText side C.ToolResultText sibling True True]])
    [C.ContextTextVersion ref reasoning "reasoning version",
     C.ContextTextVersion ref C.ToolResultText "main version",
     C.ContextTextVersion side C.ToolResultText "sibling version"] [] [] []
  C.InspectOriginalTextWith key C.ToolResultText
    | key == ref -> pure (C.OriginalTextAvailable original)
    | key == side -> pure (C.OriginalTextAvailable sibling)
  C.StageContextWith patch
    | patch == C.ContextPatch [C.ReplaceContextText ref C.ToolResultText "main version" "saved"] ->
        pure (C.ContextStaged (C.ContextTransaction "staged"))
    | otherwise -> error "unexpected replacement, sibling or reasoning edit"
  _ -> error "unexpected context operation"
  where ref = C.ContextReference "obs"
        side = C.ContextReference "side"
        reasoning = C.ReasoningText 0

data Candidate = Candidate { candidateRoot :: Int } deriving (Generic, FromJSON, A.JsonSchema)
data Actions mode = Actions { square :: mode A.:- Jig.Slotted Candidate Int } deriving Generic

worker :: A.AgentSpec (Jig.MathTools Actions) Jig.MathEffects
worker = Jig.mathSpec $ Actions $ Jig.slottedTool "squares" "Square." $ \(Candidate n) ->
  pure $ if n < 0 || n > 100 then Left "Try 0 through 100."
         else Right (Jig.Observation (T.pack (show n)) "digit" (n*n) (T.pack (show (n*n))))

idle :: e a -> Eff effects a
idle _ = error "unexpected effect"

dispatch :: Text -> Int -> Value
dispatch status n = case A.compileInstalledTools (A.specTools worker) of
  Left issue -> error (show issue)
  Right tools -> case run $ interpret idle $ interpret idle $ interpret idle $ interpret idle $ interpret idle $
      interpret (context "" "" "") $ A.dispatch tools "square" (object ["candidateRoot" .= n]) of
    Right (A.ToolDispatchSuccess value shown) -> item status shown value
    Left issue -> error (show issue)

foldOne :: Text -> Text -> Text -> Text -> Either Text Int
foldOne domain original current sibling = run $ interpret (context original current sibling) $
  Jig.foldBranch domain $ \_ -> Right [(25 :: Int, "saved")]

examples :: Member Check.RecipeCheck e => Eff e ()
examples = do
  let observed = dispatch "published" 5
      receipt = envelope "main" "published"
      issued = encodeValue (receipt [observed])
      sibling n = encodeValue (envelope "side" "published" [dispatch "published" n])
      evaluate source = foldOne "squares" source source (sibling 6)
      ineligible name value = Check.check name (isLeft (evaluate (encodeValue value)))
      page = S.Page "jig/squares" (Just "last")
        [S.Entry "x" (25 :: Int) "25", S.Entry "y" 36 "36"] S.NoChange
      batch = item "published" (S.present page) (Right page :: Either Text (S.Page Int))
      open = S.verified "jig/squares" [((), S.Original (receipt [observed]))]
  Check.check "single published square has the matching presentation"
    (S.observations open == [S.Entry "digit" (25 :: Int) "25"])
  Check.check "fold keeps reasoning and sibling call" (evaluate issued == Right 1)
  Check.check "domain checked" (isLeft (foldOne "other" issued issued (sibling 6)))
  Check.check "altered live text excluded" (isLeft (foldOne "squares" issued (issued <> " ") (sibling 6)))
  Check.check "ambiguous originals excluded" (isLeft (foldOne "squares" issued issued (sibling 5)))
  ineligible "rejected input excluded" (receipt [dispatch "published" (-1)])
  ineligible "unpublished receipt excluded" (envelope "main" "pending" [observed])
  ineligible "unpublished presentation excluded" (receipt [dispatch "pending" 5])
  ineligible "multi-item receipts excluded" (receipt [observed,observed])
  ineligible "batch page excluded" (receipt [batch])
