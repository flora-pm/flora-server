module Flora.VersionMultirangeSpec where

import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Pool (Pool, withResource)
import Data.Vector qualified as Vector
import Database.PostgreSQL.Simple (Connection, FromRow, Only (..), Query, ToRow)
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.FromField (FromField)
import Distribution.Compiler (CompilerFlavor (..))
import Distribution.Types.Version (Version, mkVersion, version0)
import Distribution.Types.VersionRange
import Effectful.Reader.Static qualified as Reader
import Hedgehog (Gen, Property, check, evalIO, forAll, property, tripping, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Optics.Core
import RequireCallStack

import Distribution.VersionMultirange
import Flora.Database (withReadOnlyPool)
import Flora.Domain.Import.Package (extractTestedWith)
import Flora.Environment.Env
import Flora.Model.Package.Types
import Flora.Model.Release.Query qualified as Query
import Flora.Model.Release.Types
import Flora.TestUtils

spec :: RequireCallStack => TestEff TestTree
spec =
  testThese
    "version_multirange parity with Cabal"
    [ testThis "Cabal version order equals Postgres int[] order" testOrder
    , testThis "withinRange equals Postgres containment" testContainment
    , testThis "Multirange round-trips through Postgres and JSON" testRoundTrip
    , testThis "Postgres union and intersection normalise like Cabal" testNormalisation
    , testThese "Stored text" (fmap storedTest storedCases)
    , testThese "Text input" (fmap inputTest inputCases)
    , testThis "Import keeps the declared GHC ranges" testExtractTestedWith
    , testThis "tested_with round-trips through releases" testReleaseRoundTrip
    ]

testOrder :: TestEff ()
testOrder = checkWithPool $ \pool -> withTests 500 . property $ do
  a <- forAll genVersion
  b <- forAll genVersion
  (lessThan, equal) <- evalIO $ queryOne pool "SELECT a < b, a = b FROM (SELECT ?::int[], ?::int[]) AS t(a, b)" (a, b)
  let postgresOrder
        | lessThan = LT
        | equal = EQ
        | otherwise = GT
  postgresOrder === compare a b

testContainment :: TestEff ()
testContainment = checkWithPool $ \pool -> withTests 1000 . property $ do
  range <- forAll genVersionRange
  version <- forAll genVersion
  contained <- evalIO $ queryScalar pool "SELECT ? @> ?::int[]" (fromVersionRange range, version)
  contained === withinRange version range

testRoundTrip :: TestEff ()
testRoundTrip = checkWithPool $ \pool -> withTests 500 . property $ do
  multirange <- forAll (fromVersionRange <$> genVersionRange)
  fromPostgres <- evalIO $ queryScalar pool "SELECT ?" (Only multirange)
  fromPostgres === multirange
  tripping multirange Aeson.encode Aeson.eitherDecode

testNormalisation :: TestEff ()
testNormalisation = checkWithPool $ \pool -> withTests 500 . property $ do
  r1 <- forAll genVersionRange
  r2 <- forAll genVersionRange
  result <- evalIO $ queryOne pool "SELECT a + b, a * b FROM (SELECT ?, ?) AS t(a, b)" (fromVersionRange r1, fromVersionRange r2)
  result === (fromVersionRange (unionVersionRanges r1 r2), fromVersionRange (intersectVersionRanges r1 r2))

storedCases :: [(String, VersionRange, String)]
storedCases =
  [ ("^>= 4", majorBoundVersion (mkVersion [4]), "{[{4},\"{4,1}\")}")
  , ("< 0", earlierVersion version0, "{}")
  , ("-any", anyVersion, "{[{0},)}")
  , ("-none", noVersion, "{}")
  , ("== 999999999.*", withinVersion (mkVersion [999999999]), "{[{999999999},{1000000000})}")
  , ("== 999999999.1.*", withinVersion (mkVersion [999999999, 1]), "{[\"{999999999,1}\",\"{999999999,2}\")}")
  , ("^>= 1.999999999", majorBoundVersion (mkVersion [1, 999999999]), "{[\"{1,999999999}\",\"{1,1000000000}\")}")
  , ("Mixed bound quoting", intersectVersionRanges (orLaterVersion (mkVersion [1])) (orEarlierVersion (mkVersion [1, 0])), "{[{1},\"{1,0}\"]}")
  ]

storedTest :: RequireCallStack => (String, VersionRange, String) -> TestEff TestTree
storedTest (name, range, expected) = testThis name $ do
  stored <- runScalar "SELECT (?)::text" (Only (fromVersionRange range))
  assertEqual "Stored text" expected stored

inputCases :: [(String, ByteString, Maybe VersionMultirange)]
inputCases =
  [ ("An open lower end reads as version0 inclusive", "{(,{1})}", Just (fromVersionRange (earlierVersion (mkVersion [1]))))
  , ("Backslash escapes outside quotes", "{[{9\\,4\\,8},{9\\,4\\,8}]}", Just point948)
  , ("Backslash escapes inside quotes", "{[\"{9\\,4\\,8}\",\"{9\\,4\\,8}\"]}", Just point948)
  , ("A bound with a dimension prefix is rejected", "{[\"[0:1]={9,4}\",\"[0:1]={9,4}\"]}", Nothing)
  ]
  where
    point948 = fromVersionRange (thisVersion (mkVersion [9, 4, 8]))

inputTest :: RequireCallStack => (String, ByteString, Maybe VersionMultirange) -> TestEff TestTree
inputTest (name, input, expected) = testThis name $ do
  assertEqual "Parser" expected (either (const Nothing) Just (parseVersionMultirange input))
  for_ expected $ \multirange -> do
    fromPostgres <- runScalar "SELECT ?::version_multirange" (Only input)
    assertEqual "Postgres" multirange fromPostgres

testExtractTestedWith :: TestEff ()
testExtractTestedWith = do
  assertEqual
    "GHC terms are kept as ranges, other compilers are discarded"
    (fromVersionRange (unionVersionRanges (orLaterVersion (mkVersion [8, 6])) (thisVersion (mkVersion [8, 4, 4]))))
    ( extractTestedWith
        [ (GHC, orLaterVersion (mkVersion [8, 6]))
        , (GHCJS, thisVersion (mkVersion [8, 4]))
        , (GHC, thisVersion (mkVersion [8, 4, 4]))
        ]
    )
  assertEqual "No GHC term gives an empty multirange" (fromVersions []) (extractTestedWith [(GHCJS, anyVersion)])

testReleaseRoundTrip :: RequireCallStack => TestEff ()
testReleaseRoundTrip = do
  FloraEnv{pool} <- Reader.ask
  package <- instantiatePackage randomPackageTemplate
  release <-
    instantiateRelease $
      randomReleaseTemplate
        & #packageId
          .~ pure package.packageId
        & #testedWith
          .~ pure (fromVersions [mkVersion [9, 4, 8], mkVersion [9, 2, 1, 20211030]])
  mRelease <- withReadOnlyPool pool $ Query.getReleaseById release.releaseId
  fetched <- assertJust "Release was not found" mRelease
  assertEqual
    "tested_with round-trips through releases"
    (Vector.fromList [mkVersion [9, 2, 1, 20211030], mkVersion [9, 4, 8]])
    (pointVersions fetched.testedWith)

checkWithPool :: (Pool Connection -> Property) -> TestEff ()
checkWithPool mkProperty = do
  FloraEnv{pool} <- Reader.ask
  passed <- liftIO $ check (mkProperty pool)
  assertBool passed

queryOne :: (FromRow r, ToRow q) => Pool Connection -> Query -> q -> IO r
queryOne pool sql params = do
  rows <- withResource pool $ \conn -> PG.query conn sql params
  case rows of
    [row] -> pure row
    _ -> fail ("Expected one row, got " <> show (length rows))

queryScalar :: (FromField a, ToRow q) => Pool Connection -> Query -> q -> IO a
queryScalar pool sql params = fromOnly <$> queryOne pool sql params

runScalar :: (FromField a, ToRow q) => Query -> q -> TestEff a
runScalar sql params = do
  FloraEnv{pool} <- Reader.ask
  liftIO $ queryScalar pool sql params

genVersion :: Gen Version
genVersion = mkVersion <$> Gen.list (Range.linear 1 5) genComponent
  where
    genComponent =
      Gen.frequency
        [ (9, Gen.int (Range.constant 0 3))
        , (1, Gen.element [9, 10, 999999999])
        ]

genVersionRange :: Gen VersionRange
genVersionRange = go (4 :: Int)
  where
    go 0 = leaf
    go depth =
      Gen.frequency
        [ (2, leaf)
        , (1, unionVersionRanges <$> go (depth - 1) <*> go (depth - 1))
        , (1, intersectVersionRanges <$> go (depth - 1) <*> go (depth - 1))
        ]
    leaf =
      Gen.choice
        [ pure anyVersion
        , pure noVersion
        , pure (earlierVersion version0)
        , thisVersion <$> genVersion
        , laterVersion <$> genVersion
        , orLaterVersion <$> genVersion
        , earlierVersion <$> genVersion
        , orEarlierVersion <$> genVersion
        , majorBoundVersion <$> genVersion
        , withinVersion <$> genVersion
        ]
