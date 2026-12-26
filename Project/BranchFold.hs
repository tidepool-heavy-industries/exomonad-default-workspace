{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Replace each ledger observation once. Keep the issuing response and all
-- other outputs intact, including calls that shared the same model round.
module Project.BranchFold (retire, checks) where

import Control.Monad (guard)
import Control.Monad.Freer (Eff, Member)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Project.Receipt as R
import Tidepool.Aeson.Value (Value (..), eitherDecodeValue)
import qualified Tidepool.Agent.Context as C
import Tidepool.Effects.Core (ContextReadWrite)

-- Each expected result must still have exactly one active original.
select :: Eq a => [(t,a)] -> [(a,Text)] -> Either Text [(t,Text)]
select active requested
  | null requested || length (nub (map fst requested)) /= length requested =
      Left "Select distinct observations."
  | otherwise = traverse choose requested
  where
    choose (key,note) = case [target | (target,value) <- active, key == value] of
      [target] -> Right (target,note)
      _ -> Left "Expected one active original for each ledger entry."

retire :: (Member ContextReadWrite e, Eq a)
       => (Value -> Maybe a) -> ([a] -> Either Text [(a,Text)]) -> Eff e (Either Text Int)
retire decode choose = do
  context <- C.getContext
  let targets = C.textTargets context
  active <- catMaybes <$> mapM (original decode)
    [t | t <- targets, C.targetSelector t == C.ToolResultText]
  -- Choose against the same verified originals that the patch consumes.
  -- A previously successful fold is already projected and cannot be reused.
  case choose (map snd active) >>= select active of
    Left problem -> pure (Left problem)
    Right chosen -> do
      let patch = C.contextPatch (map (uncurry C.replaceText) chosen)
      case C.previewContext context patch of
        Left why -> pure (Left (T.take 360 (T.pack (show why))))
        Right _ -> do
          staged <- C.stageContext patch
          pure $ case staged of
            C.ContextStaged _ -> Right (length chosen)
            C.ContextStageRefused why -> Left (T.take 360 (T.pack (show why)))

original :: Member ContextReadWrite e
         => (Value -> Maybe a) -> C.ContextTextTarget -> Eff e (Maybe (C.ContextTextTarget,a))
original decode target = do
  observed <- C.inspectOriginalText (C.targetReference target) C.ToolResultText
  pure $ do
    C.OriginalTextAvailable raw <- Just observed
    guard (raw == C.targetText target)
    Right receipt <- pure (eitherDecodeValue raw)
    (_,Object item) <- R.committed receipt
    Object presentation <- Map.lookup "presentation" item
    guard (Map.lookup "status" presentation == Just (String "published"))
    value <- Map.lookup "value" item
    fact <- decode value
    pure (target,fact)

checks :: [(Text,Bool)]
checks =
  [ ("ordered selection", select [(2::Int,y),(1,x)] pair == Right [(1,"first"),(2,"second")])
  , ("missing observation", refused (select [(1,x)] pair))
  , ("ambiguous original", refused (select [(1,x),(2,y),(3,x)] pair))
  , ("duplicate request", refused (select [(1,x)] [(x,"one"),(x,"two")]))
  , ("empty selection", refused (select [(1,x)] []))
  , ("unrelated results retained", select [(0::Int,y),(1,x)] [(x,"a")] == Right [(1,"a")])
  ]
  where
    x = 11 :: Int
    y = 12 :: Int
    pair = [(x,"first"),(y,"second")]
    refused :: Either Text [(Int,Text)] -> Bool
    refused = either (const True) (const False)
