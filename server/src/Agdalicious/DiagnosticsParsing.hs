-- | Parsing of Agda's diagnostic messages into LSP diagnostics.
--
-- Agda reports paths inside its shadow directory, so path translation is provided by
-- 'PathMapping'. This module does not depend on the shadow implementation.
module Agdalicious.DiagnosticsParsing
  ( PathMapping (..)
  , diagnosticsOf
  , diagnostic
  , messagesOf
  ) where

import Control.Lens ((^..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Lens (key, values, _String)
import Data.Text qualified as T
import Language.LSP.Protocol.Types
import Text.Read (readMaybe)

-- | Path translation for paths appearing in Agda messages.
data PathMapping = PathMapping
  { -- | Resolve a file path as written in an Agda message to the original path.
    toOriginalPath :: T.Text -> FilePath
  , -- | Rewrite shadow paths in human-readable prose back to original paths.
    toOriginalText :: T.Text -> T.Text
  }

-- | Parse all diagnostics from the responses to a @Cmd_load@.
diagnosticsOf :: PathMapping -> FilePath -> [Aeson.Value] -> [Diagnostic]
diagnosticsOf paths file = concatMap (diagnostic paths file) . concatMap messagesOf

-- | The errors and warnings of a @DisplayInfo@ response (@Error@ or @AllGoalsWarnings@).
messagesOf :: Aeson.Value -> [(DiagnosticSeverity, T.Text)]
messagesOf r =
  map (DiagnosticSeverity_Error,) (info (key "error" . key "message") <> info (key "errors" . values . key "message"))
    <> map (DiagnosticSeverity_Warning,) (info (key "warnings" . values . key "message"))
  where
    info l = r ^.. key "info" . l . _String

-- | Agda's messages start with their location: @/x/A.agda:11.5-8: error: …@.
-- Those located in another file (an import that fails) go on the first line.
diagnostic :: PathMapping -> FilePath -> (DiagnosticSeverity, T.Text) -> [Diagnostic]
diagnostic paths file (sev, msg) =
  [ case T.stripPrefix (T.pack file <> ":") msg' of -- file path may contain semicolons, this gets rid of it
      Just locAndMsg ->
        let (loc, m) = T.breakOn ":" locAndMsg
        in case range loc of
          Just r | not (T.null m) -> mk r $ T.strip $ T.drop 1 m
          _ -> fallback
      Nothing -> fallback
  ]
  where
    msg' = toOriginalText paths msg
    mk r m = Diagnostic r (Just sev) Nothing Nothing (Just "agda") m Nothing Nothing Nothing
    fallback = mk (Range (Position 0 0) (Position 0 0)) msg'

-- | @11.5@, @11.5-8@ or @11.5-12.3@ (1-based, end exclusive).
range :: T.Text -> Maybe Range
range t = case map (traverse (readMaybe . T.unpack) . T.splitOn ".") (T.splitOn "-" t) of
  [Just [l, c]] -> pos l c l c
  [Just [l, c], Just [c']] -> pos l c l c'
  [Just [l, c], Just [l', c']] -> pos l c l' c'
  _ -> Nothing
  where
    pos l c l' c' = Just (Range (Position (l - 1) (c - 1)) (Position (l' - 1) (c' - 1)))
