{-|
 - Module: Reflex.Process.GHCi.Diagnostic
 - Description: GHC's structured (JSON) diagnostics
 -
 - With @-fdiagnostics-as-json@ (GHC 9.10 and later), GHC writes each
 - diagnostic to stderr as a single line of JSON, following the schema at
 - <https://gitlab.haskell.org/ghc/ghc/-/blob/master/docs/users_guide/diagnostics-as-json-schema-1_1.json>.
-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module Reflex.Process.GHCi.Diagnostic
  ( Diagnostic(..)
  , Severity(..)
  , Span(..)
  , Position(..)
  , parseDiagnostic
  , diagnosticFile
  , isSourceFile
  , isError
  , errorCodeUrl
  ) where

import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

data Diagnostic = Diagnostic
  { _diagnostic_severity :: !Severity
  , _diagnostic_span :: !(Maybe Span)
  , _diagnostic_code :: !(Maybe Int)
  -- ^ As listed at <https://errors.haskell.org>: see 'errorCodeUrl'.
  , _diagnostic_message :: ![Text]
  -- ^ The message, in the separate parts GHC prints as bullet points.
  , _diagnostic_hints :: ![Text]
  , _diagnostic_flags :: ![Text]
  -- ^ The warning flags responsible, without their @-W@.
  }
  deriving (Eq, Ord, Show, Generic)

-- | 'Severity_Error' includes warnings promoted by @-Werror@.
data Severity = Severity_Error | Severity_Warning
  deriving (Eq, Ord, Show, Read, Enum, Bounded, Generic)

data Span = Span
  { _span_file :: !FilePath
  , _span_start :: !Position
  , _span_end :: !Position
  }
  deriving (Eq, Ord, Show, Generic)

-- | 1-based.
data Position = Position
  { _position_line :: !Int
  , _position_column :: !Int
  }
  deriving (Eq, Ord, Show, Generic)

-- | Parse one line of GHC's output as a diagnostic, if it is one.
parseDiagnostic :: ByteString -> Maybe Diagnostic
parseDiagnostic l
  -- Cheap test first: the vast majority of lines aren't JSON at all.
  | "{" `BS.isPrefixOf` l = decodeStrict l
  | otherwise = Nothing

instance FromJSON Diagnostic where
  parseJSON = withObject "Diagnostic" $ \o -> Diagnostic
    <$> o .: "severity"
    <*> o .:? "span"
    <*> o .:? "code"
    <*> o .: "message"
    -- Lenient: an unexpected hint shouldn't cost us the whole diagnostic.
    <*> (foldMap (\case String h -> [h]; _ -> []) <$> o .:? "hints" .!= ([] :: [Value]))
    <*> (maybe (pure []) flags =<< o .:? "reason")
    where
      flags :: Value -> Parser [Text]
      flags = withObject "reason" $ \r -> r .:? "flags" .!= []

instance FromJSON Severity where
  parseJSON = withText "Severity" $ \s -> case s of
    "Error" -> pure Severity_Error
    "Warning" -> pure Severity_Warning
    _ -> fail $ "unknown severity: " <> T.unpack s

instance FromJSON Span where
  parseJSON = withObject "Span" $ \o -> Span
    <$> o .: "file"
    <*> o .: "start"
    <*> o .: "end"

instance FromJSON Position where
  parseJSON = withObject "Position" $ \o -> Position
    <$> o .: "line"
    <*> o .: "column"

-- | The file a diagnostic is about. Not every diagnostic is about a file on
-- disk: errors in expressions typed at the prompt have @\<interactive\>@, and
-- some have no location at all, for which this gives the empty string.
diagnosticFile :: Diagnostic -> FilePath
diagnosticFile = maybe "" _span_file . _diagnostic_span

-- | Whether a 'diagnosticFile' is a file on disk, rather than, say, an
-- expression typed at the prompt.
isSourceFile :: FilePath -> Bool
isSourceFile f = not (null f) && take 1 f /= "<"

isError :: Diagnostic -> Bool
isError = (== Severity_Error) . _diagnostic_severity

-- | Documentation for a diagnostic code.
errorCodeUrl :: Int -> Text
errorCodeUrl c = "https://errors.haskell.org/messages/GHC-" <> T.justifyRight 5 '0' (T.pack (show c))
