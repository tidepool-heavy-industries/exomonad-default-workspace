{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Targeted discovery in the executing notebook's installation and source view.
module Project.Discover (effects, find, modules, origin, OriginError (..), hints) where

import Control.Monad.Freer (Eff, Member)
import Data.Bifunctor (first)
import Data.Text (Text)
import qualified Tidepool.Data.Text as T
import qualified Tidepool.Effects.Authored as E
import Tidepool.Internal.ActorProfiles (toolEffectName)
import qualified Tidepool.Introspection as I

-- | Effect membership in this execution. Grants and provider configuration
-- are separate observations.
effects :: Member E.RuntimeInfo es => Eff es (Either E.RuntimeInfoError [Text])
effects = fmap (map effectName . E.effectDocsEffects) <$> E.currentEffectDocs

-- | Search the executing row's catalogue for a name or words. Each hit gives
-- the effect and matching signatures, or the effect description and imports.
find :: Member E.RuntimeInfo es => Text -> Eff es (Either E.RuntimeInfoError [(Text, [Text])])
find query = fmap (concatMap matching . E.effectDocsEffects) <$> E.currentEffectDocs
  where
    terms = T.words (T.toLower query)
    matches fields =
      let text = T.toLower (T.unwords fields)
      in not (null terms) && all (`T.isInfixOf` text) terms
    matching effect = case E.effectDocumentationBody effect of
      E.EffectDocumentationMissing -> []
      E.EffectDocumentationAvailable facts ->
        let description = E.effectDocumentationDescription facts : E.effectDocumentationImports facts
            signatures =
              [ E.effectOperationSignature operation
              | operation <- E.effectDocumentationOperations facts
              , matches (effectName effect : E.effectOperationSignature operation : E.effectOperationContract operation)
              ]
        in case signatures of
          [] -> [(effectName effect, description) | matches (effectName effect : description)]
          _ -> [(effectName effect, signatures)]

effectName :: E.EffectDocumentation -> Text
effectName = toolEffectName . E.effectDocumentationIdentity

-- | Filter the active source revision's importable modules by name. An empty
-- filter lists the whole roster. Use introspection for lexical bindings.
modules :: Member E.Source es => Text -> Eff es (Either E.SourceError [Text])
modules fragment = fmap select <$> E.sourceStatus
  where
    select = filter (T.isInfixOf (T.toLower fragment) . T.toLower)
      . map E.sourceModuleName . E.revisionModules . E.statusActive

data OriginError = DeclarationUnavailable I.QueryError | CapturedSourceUnavailable I.IdentifierRef E.SourceError
  deriving (Show)

-- | Resolve a name and read its defining module in the executing revision.
-- The returned source is paired with its revision identity.
origin :: (Member I.Introspection es, Member E.Source es)
  => I.NameQuery -> Eff es (Either OriginError (I.IdentifierRef, (Text, Text)))
origin query = do
  declaration <- I.info query
  case declaration of
    Left problem -> pure (Left (DeclarationUnavailable problem))
    Right info -> do
      let ref = I.inspectedIdentifier info
      source <- E.readSourceModule (I.identifierModule ref)
      pure ((,) ref <$> first (CapturedSourceUnavailable ref) source)

-- | Starting points for intents that cross the effect catalogue and libraries.
hints :: [(Text, Text)]
hints =
  [ ("recognize a pattern", "Jev.Operators is J in this notebook. Use J.ask1 with J.state and one J.noul question. See exomonad-jev for question and answer composition.")
  , ("read a known URL", "Look up webFetchTextRaw. For provider-backed discovery use Persona.Web.search.")
  , ("inspect a binding", "Use Tidepool.Introspection.info or typeOf, then Project.Discover.origin when you need the defining source.")
  , ("recover a cell result", "Use Project.Notebook.lastCell for the latest retained notebook receipt.")
  , ("change how a value looks", "Wrap it in your own newtype with a Display instance. Use the original value to restore its usual display.")
  ]
