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
import Data.List (nub)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text qualified as T
import Language.LSP.Protocol.Types
import System.FilePath (isAbsolute, normalise)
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

-- | Agda diagnostic layouts with special handling. `OtherAgdaError` use the ordinary
-- single-location or generic aggregate parser.
data AgdaErrorKind
  = UnsolvedConstraintsError
  | TerminationIssueError
  | UnsolvedMetasError
  | OtherAgdaError
  deriving (Eq, Show)

-- | Identify the error kind from the @[ErrorCode]@ Agda prints after
-- @error:@/@warning:@.
agdaErrorKind :: T.Text -> AgdaErrorKind
agdaErrorKind msg
  | hasCode "UnsolvedConstraints" = UnsolvedConstraintsError
  | hasCode "TerminationIssue" = TerminationIssueError
  | hasCode "UnsolvedInteractionMetas" || hasCode "UnsolvedMetas" = UnsolvedMetasError
  | otherwise = OtherAgdaError
  where
    hasCode code = ("error: [" <> code <> "]") `T.isInfixOf` msg || ("warning: [" <> code <> "]") `T.isInfixOf` msg

-- | The headers that introduce a block of context around nested errors.
-- New Agda context headers can be added here without changing the parser.
data ContextKind = CheckDefinitionContext | ProblematicCallContext
  deriving (Eq, Show)

contextKind :: T.Text -> Maybe ContextKind
contextKind line
  | "Check definition of " `T.isPrefixOf` content = Just CheckDefinitionContext
  | "Problematic call" `T.isPrefixOf` content = Just ProblematicCallContext
  | otherwise = Nothing
  where
    content = T.stripStart line

-- | A line of an Agda message together with its parsed location marker.
data ParsedLine = ParsedLine
  { parsedIndex :: Int
  , parsedText :: T.Text
  , parsedIndent :: Int
  , parsedMarker :: Maybe (T.Text, Range, T.Text)
  }

-- | A nested error location found inside an aggregate message.
data LocatedError = LocatedError
  { locatedLine :: Int
  , locatedIndent :: Int
  , locatedRange :: Range
  , locatedBody :: T.Text
  }

-- | Agda's messages contain locations as @<file>:<line>.<col>[-…]:@.
-- Dispatch on the error kind for messages with known aggregate layouts;
-- otherwise parse an ordinary leading location or a generic aggregate message.
diagnostic :: PathMapping -> FilePath -> (DiagnosticSeverity, T.Text) -> [Diagnostic]
diagnostic paths file (sev, msg) =
  case agdaErrorKind msg of
    UnsolvedConstraintsError -> unsolvedConstraintsDiagnostics paths file sev msg
    TerminationIssueError -> terminationIssueDiagnostics paths file sev msg
    UnsolvedMetasError -> unsolvedMetasDiagnostics paths file sev msg
    OtherAgdaError ->
      case leadingLocation paths file msg of
        Just (rng, bodyLines) -> [mkDiagnostic sev rng Nothing (renderMessage paths bodyLines)]
        Nothing -> aggregateDiagnostics paths file sev msg

-- | @UnsolvedConstraints@ messages have a general explanation followed by
-- constraint blocks such as @Check definition of …@ and @Has PTS rule: …@.
-- The blocks containing location markers become diagnostics with their context.
unsolvedConstraintsDiagnostics :: PathMapping -> FilePath -> DiagnosticSeverity -> T.Text -> [Diagnostic]
unsolvedConstraintsDiagnostics = aggregateDiagnostics

-- | @TerminationIssue@ has a top-level location plus nested
-- @(at <file>:<line>.<col>-<col>)@ references under @Problematic call:@ headers.
terminationIssueDiagnostics :: PathMapping -> FilePath -> DiagnosticSeverity -> T.Text -> [Diagnostic]
terminationIssueDiagnostics paths file sev msg =
  case leadingLocation paths file msg of
    Just (rng, bodyLines) ->
      let related = terminationRelatedInformation paths msg
      in [mkDiagnostic sev rng related (renderMessage paths bodyLines)]
    Nothing -> aggregateDiagnostics paths file sev msg

terminationRelatedInformation :: PathMapping -> T.Text -> Maybe [DiagnosticRelatedInformation]
terminationRelatedInformation paths msg =
  let lines' = T.lines msg
      related =
        [ DiagnosticRelatedInformation
            (Location (filePathToUri (toOriginalPath paths rawPath)) rng)
            (renderMessage paths (problematicCallContext lines' lineIdx))
        | (lineIdx, rawPath, rng) <- inlineAtLocations lines'
        ]
  in if null related then Nothing else Just related

-- | The @Problematic call:@ context containing an inline @(at …)@ reference.
problematicCallContext :: [T.Text] -> Int -> [T.Text]
problematicCallContext lines' lineIdx =
  case header of
    Just (headerIdx, _) ->
      filter (not . T.isInfixOf "(at ") (take (lineIdx - headerIdx) (drop headerIdx lines'))
    Nothing -> ["Problematic call"]
  where
    header =
      listToMaybe
        [ (idx, line)
        | (idx, line) <- reverse (zip [0 .. lineIdx - 1] (take lineIdx lines'))
        , contextKind line == Just ProblematicCallContext
        ]

-- | Inline @(at <file>:<line>.<col>-<col>)@ locations in a message.
inlineAtLocations :: [T.Text] -> [(Int, T.Text, Range)]
inlineAtLocations lines' =
  [ (lineIdx, path, rng)
  | (lineIdx, line) <- zip [0 ..] lines'
  , (path, rng) <- atLocationsOnLine line
  ]

atLocationsOnLine :: T.Text -> [(T.Text, Range)]
atLocationsOnLine = go
  where
    go text = case T.breakOn "(at " text of
      (_, rest)
        | T.null rest -> []
        | otherwise ->
            let after = T.drop 4 rest
                (inside, suffix) = T.breakOn ")" after
                remaining = T.drop 1 suffix
                here = case parseBareLocation (T.strip inside) of
                  Just (path, rng) -> [(path, rng)]
                  Nothing -> []
            in here <> go remaining

-- | @UnsolvedInteractionMetas@ / @UnsolvedMetas@ list their locations under
-- @… at the following locations:@; emit one diagnostic for each listed location.
unsolvedMetasDiagnostics :: PathMapping -> FilePath -> DiagnosticSeverity -> T.Text -> [Diagnostic]
unsolvedMetasDiagnostics paths file sev msg =
  let lines' = T.lines msg
      leading = leadingLocation paths file msg
      baseMessage = maybe (renderMessage paths lines') (renderMessage paths . snd) leading
      listed = listedLocations paths file lines'
  in case nub listed of
       [] -> case leading of
         Just (rng, bodyLines) -> [mkDiagnostic sev rng Nothing (renderMessage paths bodyLines)]
         Nothing -> [fallbackDiagnostic paths sev msg]
       ranges -> [mkDiagnostic sev rng Nothing baseMessage | rng <- ranges]

listedLocations :: PathMapping -> FilePath -> [T.Text] -> [Range]
listedLocations paths file lines' =
  case dropWhile (not . ("at the following locations:" `T.isInfixOf`)) lines' of
    [] -> []
    _ : rest ->
      [ rng
      | line <- rest
      , Just (path, rng) <- [parseBareLocation (T.strip line)]
      , sameFile paths file path
      ]

-- | Generic aggregate parser: collect indented location markers for this file
-- and attach the nearest enclosing context block (if any) to each diagnostic.
aggregateDiagnostics :: PathMapping -> FilePath -> DiagnosticSeverity -> T.Text -> [Diagnostic]
aggregateDiagnostics paths file sev msg =
  let parsed = parseLines (T.lines msg)
      located =
        [ LocatedError (parsedIndex line) (parsedIndent line) rng body
        | line <- parsed
        , Just (path, rng, body) <- [parsedMarker line]
        , sameFile paths file path
        ]
  in if null located
       then [fallbackDiagnostic paths sev msg]
       else
         [ mkDiagnostic sev (locatedRange err) Nothing
             (renderMessage paths (contextForLocated parsed err))
         | err <- located
         ]

leadingLocation :: PathMapping -> FilePath -> T.Text -> Maybe (Range, [T.Text])
leadingLocation paths file msg =
  case T.lines msg of
    firstLine : rest
      | Just (path, rng, body) <- parseLocation (T.stripStart firstLine)
      , sameFile paths file path -> Just (rng, body : rest)
    _ -> Nothing

parseLines :: [T.Text] -> [ParsedLine]
parseLines lines' =
  [ ParsedLine idx line (indentOf line) (parseLocation (T.stripStart line))
  | (idx, line) <- zip [0 ..] lines'
  ]

-- | The lines shown in the diagnostic for a nested location: the enclosing
-- context block when there is one, otherwise its own line and continuation.
contextForLocated :: [ParsedLine] -> LocatedError -> [T.Text]
contextForLocated parsed err =
  case header of
    Just headerLine ->
      let headerIdx = parsedIndex headerLine
          headerIndent = parsedIndent headerLine
          blockEnd =
            fromMaybe (length parsed) $
              listToMaybe
                [ parsedIndex line
                | line <- drop (headerIdx + 1) parsed
                , parsedIndent line <= headerIndent
                ]
      in map prettyLine (take (blockEnd - headerIdx) (drop headerIdx parsed))
    Nothing -> locatedBody err : continuation
  where
    header =
      listToMaybe
        [ line
        | line <- reverse (take (locatedLine err) parsed)
        , contextKind (parsedText line) /= Nothing
        , parsedIndent line < locatedIndent err
        ]
    continuation =
      map parsedText $
        takeWhile
          (\line -> parsedMarker line == Nothing && parsedIndent line >= locatedIndent err)
          (drop (locatedLine err + 1) parsed)
    prettyLine line =
      case parsedMarker line of
        Just (_, _, body) -> T.replicate (parsedIndent line) " " <> T.strip body
        Nothing -> parsedText line

indentOf :: T.Text -> Int
indentOf line = T.length line - T.length (T.stripStart line)

-- | Parse a leading or indented location marker, on a line e.g.
-- @C:\\x\\A.agda:11.5-8:@ (works with colons in Windows paths too).
-- Returns a triple (file path, LSP range, rest of line)
parseLocation :: T.Text -> Maybe (T.Text, Range, T.Text)
parseLocation line = go "" line
  where
    go prefix t = case T.breakOn ":" t of
      (before, rest)
        | T.null rest -> Nothing
        | otherwise ->
            let path = prefix <> before
                after = T.drop 1 rest
                (loc, more) = T.breakOn ":" after
            in if T.null more
                 then Nothing
                 else case range loc of
                   Just r | isAbsolute (T.unpack path) -> Just (path, r, T.drop 1 more)
                   _ -> go (path <> ":") after

-- | Parse a location without a trailing colon/body, e.g. the ones in
-- @(at C:\\x\\A.agda:7.13-14)@.
parseBareLocation :: T.Text -> Maybe (T.Text, Range)
parseBareLocation line = go "" line
  where
    go prefix t = case T.breakOn ":" t of
      (before, rest)
        | T.null rest -> Nothing
        | otherwise ->
            let path = prefix <> before
                after = T.drop 1 rest
            in case range after of
              Just r | isAbsolute (T.unpack path) -> Just (path, r)
              _ -> go (path <> ":") after

-- | Whether a path in an Agda message is the document being loaded.
sameFile :: PathMapping -> FilePath -> T.Text -> Bool
sameFile paths file raw = normalise (toOriginalPath paths raw) == normalise file

mkDiagnostic :: DiagnosticSeverity -> Range -> Maybe [DiagnosticRelatedInformation] -> T.Text -> Diagnostic
mkDiagnostic sev rng related diagMsg =
  Diagnostic rng (Just sev) Nothing Nothing (Just "agda") diagMsg Nothing related Nothing

fallbackDiagnostic :: PathMapping -> DiagnosticSeverity -> T.Text -> Diagnostic
fallbackDiagnostic paths sev msg =
  mkDiagnostic sev (Range (Position 0 0) (Position 0 0)) Nothing (toOriginalText paths msg)

renderMessage :: PathMapping -> [T.Text] -> T.Text
renderMessage paths = toOriginalText paths . T.strip . T.intercalate "\n"

-- | @11.5@, @11.5-8@ or @11.5-12.3@ (1-based, end exclusive).
range :: T.Text -> Maybe Range
range t = case map (traverse (readMaybe . T.unpack) . T.splitOn ".") (T.splitOn "-" t) of
  [Just [l, c]] -> pos l c l c
  [Just [l, c], Just [c']] -> pos l c l c'
  [Just [l, c], Just [l', c']] -> pos l c l' c'
  _ -> Nothing
  where
    pos l c l' c' = Just (Range (Position (l - 1) (c - 1)) (Position (l' - 1) (c' - 1)))
