module Distribution.VersionMultirange
  ( VersionMultirange (..)
  , fromVersionRange
  , toVersionRange
  , fromVersions
  , pointVersions
  , renderVersionMultirange
  , parseVersionMultirange
  ) where

import Control.Applicative (optional, (<|>))
import Control.DeepSeq (NFData (..))
import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import Data.Aeson qualified as Aeson
import Data.Attoparsec.ByteString.Char8 (Parser)
import Data.Attoparsec.ByteString.Char8 qualified as P
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.List (intersperse)
import Data.Text (Text)
import Data.Text.Display
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Database.PostgreSQL.Simple.FromField (FromField (..), ResultError (..), returnError)
import Database.PostgreSQL.Simple.ToField (Action (..), ToField (..))
import Distribution.Types.Version (Version, mkVersion, version0, versionNumbers)
import Distribution.Types.VersionInterval
import Distribution.Types.VersionRange (VersionRange, noVersion, thisVersion, unionVersionRanges)

newtype VersionMultirange = VersionMultirange VersionIntervals
  deriving stock (Eq, Show)

instance NFData VersionMultirange where
  rnf (VersionMultirange intervals) = foldr rnfInterval () (unVersionIntervals intervals)
    where
      rnfInterval (VersionInterval (LowerBound lower _) upper) acc =
        rnf lower `seq` rnfUpper upper `seq` acc
      rnfUpper NoUpperBound = ()
      rnfUpper (UpperBound version _) = rnf version

instance ToField VersionMultirange where
  toField multirange =
    Many
      [ Escape (encodeUtf8 (display multirange))
      , Plain "::version_multirange"
      ]

instance FromField VersionMultirange where
  fromField field Nothing = returnError UnexpectedNull field ""
  fromField field (Just bytes) = either (returnError ConversionFailed field) pure (parseVersionMultirange bytes)

instance ToJSON VersionMultirange where
  toJSON = Aeson.String . display

instance FromJSON VersionMultirange where
  parseJSON = withText "VersionMultirange" (either fail pure . parseVersionMultirange . encodeUtf8)

instance Display VersionMultirange where
  displayBuilder = displayBuilder . renderVersionMultirange

fromVersionRange :: VersionRange -> VersionMultirange
fromVersionRange = VersionMultirange . toVersionIntervals

toVersionRange :: VersionMultirange -> VersionRange
toVersionRange (VersionMultirange intervals) = fromVersionIntervals intervals

fromVersions :: Foldable f => f Version -> VersionMultirange
fromVersions = fromVersionRange . foldr (unionVersionRanges . thisVersion) noVersion

pointVersions :: VersionMultirange -> Vector Version
pointVersions (VersionMultirange intervals) =
  Vector.fromList
    [ lower
    | VersionInterval (LowerBound lower InclusiveBound) (UpperBound upper InclusiveBound) <- unVersionIntervals intervals
    , lower == upper
    ]

renderVersionMultirange :: VersionMultirange -> Text
renderVersionMultirange (VersionMultirange intervals) =
  decodeUtf8 . ByteString.toStrict . Builder.toLazyByteString $
    "{" <> mconcat (intersperse "," (fmap renderInterval (unVersionIntervals intervals))) <> "}"
  where
    renderInterval (VersionInterval (LowerBound lower lowerBound) upper) =
      openBracket lowerBound <> renderVersion lower <> "," <> renderUpper upper
    renderUpper NoUpperBound = ")"
    renderUpper (UpperBound version bound) = renderVersion version <> closeBracket bound
    openBracket InclusiveBound = "["
    openBracket ExclusiveBound = "("
    closeBracket InclusiveBound = "]"
    closeBracket ExclusiveBound = ")"
    renderVersion version =
      "\"{" <> mconcat (intersperse "," (fmap Builder.intDec (versionNumbers version))) <> "}\""

parseVersionMultirange :: ByteString -> Either String VersionMultirange
parseVersionMultirange bytes = do
  intervals <- P.parseOnly (multirangeParser <* P.endOfInput) bytes
  maybe
    (Left ("Version intervals break the Cabal invariant: " <> show intervals))
    (Right . VersionMultirange)
    (mkVersionIntervals intervals)

multirangeParser :: Parser [VersionInterval]
multirangeParser = P.char '{' *> P.sepBy rangeParser (P.char ',') <* P.char '}'

rangeParser :: Parser VersionInterval
rangeParser = do
  lowerBound <- (InclusiveBound <$ P.char '[') <|> (ExclusiveBound <$ P.char '(')
  mLower <- optional boundParser
  _ <- P.char ','
  mUpper <- optional boundParser
  upperBound <- (InclusiveBound <$ P.char ']') <|> (ExclusiveBound <$ P.char ')')
  let lower = maybe (LowerBound version0 InclusiveBound) (`LowerBound` lowerBound) mLower
      upper = maybe NoUpperBound (`UpperBound` upperBound) mUpper
  pure (VersionInterval lower upper)

boundParser :: Parser Version
boundParser = do
  text <- mconcat <$> P.many1 (quotedSegment <|> escapedChar <|> plainSegment)
  either fail pure (P.parseOnly (versionArrayParser <* P.endOfInput) text)
  where
    quotedSegment = P.char '"' *> (mconcat <$> P.many' (escapedChar <|> quotedPlain)) <* P.char '"'
    quotedPlain = P.takeWhile1 (\c -> c /= '"' && c /= '\\')
    escapedChar = P.char '\\' *> (ByteString.singleton . fromIntegral . fromEnum <$> P.anyChar)
    plainSegment = P.takeWhile1 (`notElem` (",()[]\"\\" :: String))

versionArrayParser :: Parser Version
versionArrayParser = mkVersion <$> (P.char '{' *> P.sepBy1 P.decimal (P.char ',') <* P.char '}')
