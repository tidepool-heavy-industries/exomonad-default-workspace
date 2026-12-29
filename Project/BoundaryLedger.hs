{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Only the coordinator has the snapshot and follow-up routes. Scout
-- requests carry two narrow capabilities bound to the sender's incarnation.
module Project.BoundaryLedger
  ( Finding, Ticket, ticket, charge, submit, Ledger (snapshot, extend), ledger
  , Side (..), followUp, summarize, checks ) where

import Tidepool.Abort (Abort, tryAs)
import Tidepool.Records (FsError)
import Control.Monad.Freer (Eff, Member)
import Data.Either (isLeft)
import Data.List (nub, nubBy)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Exomonad.Contrib.Actors (CoordinationEffects, coordinationActor)
import GHC.Generics (Generic)
import Project.CrossReferences (mentions)
import qualified Project.Lenses as L
import qualified Project.ProofOfRead as P
import Tidepool.Aeson.FromJSON (FromJSON)
import Tidepool.Agent.Contract (JsonSchema)
import Tidepool.Actor.Record ((:-), Call, State)
import qualified Tidepool.Actor.Record as R
import Tidepool.Actors.Exomonad (Actor, AgentRef, agentIdentity)
import Tidepool.Effects.Authored (FsRead)
import Tidepool.Effects.Core (ContextReadWrite)
import qualified Tidepool.File as F

data Side = Producer | Consumer deriving (Eq, Show)
data Finding = Finding
  { path :: Maybe Text, line :: Maybe Int, representation :: Maybe Text
  , assumedInvariant :: Maybe Text, uncheckedEdge :: Maybe Text
  , unresolvedHop :: Maybe Text, ruledOutPaths :: Maybe [Text] } deriving Generic
instance FromJSON Finding
instance JsonSchema Finding

-- Only the scout can prove a line was open. No decoder for claims or sites.
data DeadEnd = DeadEnd Text Text deriving (Eq, Show) -- display path and resolved file
data Claim site = ConfirmedEndpoint site Text Text Text [DeadEnd]
                | FrontierReached (Maybe site) Text [DeadEnd] deriving (Eq, Show)
type Identity = (Int, Int)
data Scout site = Scout
  { owner :: Identity, side :: Side, searches :: [Text], opened :: [Text]
  , frames :: Int, claim :: Maybe (Claim site) } deriving (Eq, Show)
type Book = [Scout P.Citation]
type Decision = Either Text ()

data Ledger mode = Ledger
  { records :: mode :- State Book
  , lookupPage :: mode :- Call L.Lookup (R.Reply Decision)
  , fileClaim :: mode :- Call (Claim P.Citation) (R.Reply Decision)
  , extend :: mode :- Call AgentRef (R.Reply Decision)
  , snapshot :: mode :- Call () (R.Reply Book) } deriving Generic

data Ticket = Ticket (R.Request L.Lookup Decision) (R.Request (Claim P.Citation) Decision)

ticket :: Ledger R.Client -> Ticket
ticket api = Ticket (lookupPage api) (fileClaim api)

charge :: Member Actor e => Ticket -> L.Lookup -> Eff e Decision
charge (Ticket route _) = R.call route

submit :: (Member Actor e, Member FsRead e, Member Abort e, Member ContextReadWrite e)
       => Ticket -> Finding -> Eff e Decision
submit (Ticket _ route) input = do
  verified <- case (path input, line input) of
    (Just file, Just n) -> fmap Just <$> P.cite file n
    (Nothing, Nothing) -> pure (Right Nothing)
    _ -> pure (Left "Supply path and line together.")
  case (verified, exclusions input) of
    (Left why,_) -> pure (Left why)
    (_,Left why) -> pure (Left why)
    (Right site,Right names) -> do
      files <- mapM inspect names
      case sequence files >>= validate resolved P.source input site of
        Left why -> pure (Left why)
        Right claim' -> R.call route claim'
  where
    inspect name = do
      checked <- tryAs @FsError $ F.readSnapshot name
      pure $ case checked of
        Right snap -> Right (DeadEnd name (F.snapshotPath snap))
        Left err -> Left ("Use a readable file path without notes in ruledOutPaths: " <> name <> " " <> T.pack (show err))

resolved :: P.Citation -> Text
resolved = F.referencePath . P.reference

exclusions :: Finding -> Either Text [Text]
exclusions = fmap nub . mapM L.relative . fromMaybe [] . ruledOutPaths

validate :: (s -> Text) -> (s -> Text) -> Finding -> Maybe s -> [DeadEnd] -> Either Text (Claim s)
validate file row input site deadEnds =
  case (site, representation input, assumedInvariant input, uncheckedEdge input, unresolvedHop input) of
    (Just s,_,_,_,_) | elem (file s) [key | DeadEnd _ key <- deadEnds] -> Left "A cited file cannot also be ruled out."
    (Just s, Just wire, Just law, Just edge, Nothing) | all filled [law, edge] ->
      if mentions wire (row s) then Right (ConfirmedEndpoint s wire law edge deadEnds)
      else Left ("Use one identifier from this line, without namespace or arguments: " <> T.take 200 (row s))
    (_, Nothing, Nothing, Nothing, Just hop) | filled hop -> Right (FrontierReached site hop deadEnds)
    _ -> Left "Supply path, line, representation, assumedInvariant and uncheckedEdge, or just unresolvedHop and the last known site."
  where filled = not . T.null . T.strip

new :: Identity -> Side -> Scout s
new who role = Scout who role [] [] 0 Nothing

ledger :: AgentRef -> AgentRef -> R.ActorSpec Ledger (CoordinationEffects Ledger)
ledger producer consumer = coordinationActor "boundary-ledger" Ledger
  { records = [new (agentIdentity producer) Producer, new (agentIdentity consumer) Consumer]
  , lookupPage = \query -> change (admit query)
  , fileClaim = \evidence -> change (record evidence)
  , extend = \agent -> R.get >>= commit . add (agentIdentity agent)
  , snapshot = \() -> R.get }
  where
    change f = do
      origin <- R.sender @Ledger
      R.get >>= commit . update origin f
    commit (Left reason) = pure (Left reason)
    commit (Right after) = R.put after >> pure (Right ())

update :: R.ActorInputOrigin -> (Scout s -> Either Text (Scout s)) -> [Scout s] -> Either Text [Scout s]
update origin f rows = case filter mine rows of
  [scout] | isJust (claim scout) -> Left "This scout has already filed."
          | otherwise -> do
              next <- f scout
              pure [if mine s then next else s | s <- rows]
  _ -> Left "Expected one assigned scout at this incarnation."
  where mine s = origin == R.ActorMessageFrom (owner s)

-- Debit before executing, including unsuccessful searches and parallel calls.
-- Two citation reads remain available even when the last search finds the site.
admit :: L.Lookup -> Scout s -> Either Text (Scout s)
admit query s = case query of
  L.Recall -> Right s
  L.Discovery q
    | full -> Left "Eight discovery calls used. Browse a hit or file_seam with unresolvedHop."
    | otherwise -> Right s {searches = searches s ++ [q]}
  L.OpenSource name
    | full && frames s >= 2 -> Left "Both citation reads used. Call file_seam now."
    | otherwise -> Right s {opened = name : opened s, frames = frames s + if full then 1 else 0}
  where full = length (searches s) >= 8

record :: Claim s -> Scout s -> Either Text (Scout s)
record evidence s
  | null (opened s) && null (searches s) = Left "Try a lookup first."
  | otherwise = Right s {claim = Just evidence}

-- Keep the first wave immutable. One fresh scout can pick up a missing side
-- when its peer found a concrete representation to trace back from.
frontier :: [Scout s] -> Maybe (Scout s, Text, Text)
frontier [a,b] = case (claim a, claim b) of
  (Just (FrontierReached _ hop _), Just (ConfirmedEndpoint _ wire _ _ _)) -> Just (a,hop,wire)
  (Just (ConfirmedEndpoint _ wire _ _ _), Just (FrontierReached _ hop _)) -> Just (b,hop,wire)
  _ -> Nothing
frontier _ = Nothing

followUp :: Book -> Maybe (Side, Text)
followUp rows = do
  (s,hop,wire) <- frontier rows
  pure (side s, "Trace " <> wire <> " across this gap: " <> hop <> "\nPrior evidence: " <> describe s)

add :: Identity -> [Scout s] -> Either Text [Scout s]
add who rows = case frontier rows of
  Just (s,_,_) | not (elem who (map owner rows)) -> Right (rows ++ [new who (side s)])
  _ -> Left "A follow-up needs one unresolved side and a fresh scout."

sites :: [Scout s] -> [s]
sites rows = [s | row <- rows, Just entry <- [claim row], s <- case entry of
  ConfirmedEndpoint x _ _ _ _ -> [x]
  FrontierReached x _ _ -> maybe [] (:[]) x]

joined :: Eq key => (s -> key) -> [Scout s] -> Bool
joined site = isJust . handoff site

handoff :: Eq key => (s -> key) -> [Scout s] -> Maybe Text
handoff site rows = case (found Producer, found Consumer) of
  ([(a,w)], [(b,v)]) | w == v && site a /= site b -> Just w
  _ -> Nothing
  where found role = [(s,w) | r <- rows, side r == role, Just (ConfirmedEndpoint s w _ _ _) <- [claim r]]

visited :: (s -> Text) -> [Scout s] -> [Text]
visited filePath rows = [label | DeadEnd label _ <- nubBy same dead]
  where
    live = map filePath (sites rows)
    dead = [d | r <- rows, Just entry <- [claim r], d@(DeadEnd _ key) <- excluded entry, not (elem key live)]
    same (DeadEnd _ a) (DeadEnd _ b) = a == b

excluded :: Claim s -> [DeadEnd]
excluded (ConfirmedEndpoint _ _ _ _ paths) = paths
excluded (FrontierReached _ _ paths) = paths

describe :: Scout P.Citation -> Text
describe s = T.pack (show (side s)) <> " " <> case claim s of
  Just (ConfirmedEndpoint at wire law edge _) ->
    T.pack (show at) <> " via " <> wire <> "\nAssumes " <> law <> "\nOpen edge " <> edge
  Just (FrontierReached at hop _) ->
    "frontier " <> maybe "(no verified site)" (T.pack . show) at <> "\nUnresolved " <> hop
      <> "\nAttempted " <> T.intercalate ", " (searches s ++ reverse (opened s))
  Nothing -> "no filing"

summarize :: (Member FsRead e, Member Abort e) => Book -> Eff e (Maybe Text, Text)
summarize rows = do
  stale <- mapM check (sites rows)
  let gaps = concat stale
  pure (if null gaps then handoff (\s -> (P.reference s, P.number s)) rows else Nothing, T.unlines (map describe rows ++ gaps ++
    ["Scouts ruled out " <> T.intercalate ", " dead | not (null dead)]))
  where
    dead = visited resolved rows
    check site = do
      actual <- tryAs @FsError $ F.readSnapshot (P.path site)
      pure $ case actual of
        Right src | F.snapshotReference src == P.reference site -> []
        _ -> ["Stale or unavailable citation " <> P.path site]

checks :: [(Text, Bool)]
checks =
  [ ("wrong incarnation", isLeft (act (2,1) (record a) initial))
  , ("duplicate identity", isLeft (act p (record a) (replicate 2 producer)))
  , ("unknown sender", isLeft (act other (admit q) initial))
  , ("parallel order", both == (act c (record b) initial >>= act p (record a)))
  , ("one scout cannot join", not (joined id first))
  , ("replay", isLeft (act p (record a) first))
  , ("post-filing discovery", isLeft (act p (admit q) first))
  , ("different assumptions preserved", joined id done && map claim done == [Just a, Just b])
  , ("joined symbol belongs to both endpoints", handoff id done == Just "Wire")
  , ("representation mismatch", not (pair (end "v" "other")))
  , ("one line cannot establish a boundary", not (pair (end "u" "Wire")) && not (joined (const ()) done))
  , ("dead ends deduplicated and live sites retained", visited id done == ["unused"])
  , ("frontier keeps attempted queries", map searches partial == replicate 2 ["search x"] && not (joined id partial))
  , ("one fresh hop", length second == 3 && take 2 second == partial && isLeft (add (7,3) second))
  , ("follow-up can join", either (const False) (joined id) (act other (record a) second))
  , ("wrong follow-up", all isLeft [add p partial, add other done, add other first])
  , ("empty search history", isLeft (record gap (new p Producer)))
  , ("eighth search", length (searches full) == 8 && isLeft (admit q full))
  , ("two frames", frames framed == 2 && isLeft (admit open framed))
  , ("free recall", admit L.Recall framed == Right framed)
  , ("filing at cap", claim (ok (record gap framed)) == Just gap)
  , ("pre-cap browse leaves frames", frames (ok (admit open producer)) == 0)
  , ("open world", verify model == Right a)
  , ("token and required fields", all (isLeft . verify)
       [model {representation = Just "W"}, model {uncheckedEdge = Just " "}, model {unresolvedHop = Just "?"}])
  , ("invalid or live exclusion", all (\f -> isLeft (verify model {ruledOutPaths = Just [f]})) ["../bad","u","./u"])
  , ("resolved alias of live file", isLeft (validate (const "/resolved/u") id model (Just "./u") [DeadEnd "u" "/resolved/u"]))
  , ("frontier without a source", validate id id missing Nothing [] == Right gap) ]
  where
    p = (2,2)
    c = (3,1)
    other = (4,1)
    q = L.Discovery "search x"
    open = L.OpenSource "u"
    ok = either (error . T.unpack) id
    producer = ok (admit q (new p Producer))
    initial = [producer,ok (admit q (new c Consumer))]
    act who = update (R.ActorMessageFrom who)
    end s wire = ConfirmedEndpoint s wire "law B" "edge B" [DeadEnd "alias" "unused", DeadEnd "./u" "u"]
    a = ConfirmedEndpoint "u" "Wire" "law A" "edge A" [DeadEnd "unused" "unused"]
    b = end "v" "Wire"
    gap = FrontierReached Nothing "missing" []
    first = ok (act p (record a) initial)
    pair x = joined id (ok (act c (record x) first))
    both = act c (record b) first
    done = ok both
    partial = ok (act p (record gap) initial >>= act c (record b))
    second = ok (add other partial >>= act other (admit open))
    full = iterate (ok . admit q) producer !! 7
    framed = ok (admit open full >>= admit L.Recall >>= admit open)
    model = Finding (Just "u") (Just 3) (Just "Wire") (Just "law A") (Just "edge A") Nothing (Just ["unused"])
    verify f = do
      names <- exclusions f
      validate id (const "Wire :: Item") f (Just "u") [DeadEnd n n | n <- names]
    missing = Finding Nothing Nothing Nothing Nothing Nothing (Just "missing") Nothing
