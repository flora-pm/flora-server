module Main where

import Control.Monad.Extra
import Effectful
import Effectful.Fail
import Effectful.FileSystem
import Options.Applicative
import RequireCallStack
import Sel.Hashing.Password qualified as Sel
import System.Environment (withArgs)
import System.IO
import Test.Tasty

import Flora.AdvisorySpec qualified as AdvisorySpec
import Flora.BlobSpec qualified as BlobSpec
import Flora.CabalSpec qualified as CabalSpec
import Flora.CategorySpec qualified as CategorySpec
import Flora.ConfigSpec qualified as ConfigSpec
import Flora.Database
import Flora.Domain.Import.Categories (importCategories)
import Flora.Environment (configFileParser, getFloraEnv)
import Flora.Environment.Env
import Flora.FeedSpec qualified as FeedSpec
import Flora.ImportSpec qualified as ImportSpec
import Flora.Model.PackageIndex.Update qualified as Update
import Flora.Model.User (UserCreationForm (..), mkUser)
import Flora.Model.User.Update qualified as Update
import Flora.Monitoring (registerImportMetrics)
import Flora.NoThunksSpec qualified as NoThunksSpec
import Flora.OpenApiSpec qualified as OpenApiSpec
import Flora.PackageGroupSpec qualified as PackageGroupSpec
import Flora.PackageSpec qualified as PackageSpec
import Flora.SchedulerSpec qualified as SchedulerSpec
import Flora.SearchSpec qualified as SearchSpec
import Flora.TemplateSpec qualified as TemplateSpec
import Flora.TestUtils
import Flora.UserSpec qualified as UserSpec
import Flora.VersionMultirangeSpec qualified as VersionMultirangeSpec

main :: IO ()
main = provideCallStack $ do
  hSetBuffering stdout LineBuffering
  (configFile, tastyArgs) <- execParser $ info parser forwardOptions
  env <- runEff . runFailIO . runFileSystem $ getFloraEnv configFile
  importMetrics <- runEff registerImportMetrics
  fixtures <-
    runTestEff
      ( do
          withReadWritePool env.pool cleanUp
          testMigrations env.pool
          importCategories
          withReadWritePool env.pool $ Update.createPackageIndex "local-hackage" "" "" Nothing
          withReadWritePool env.pool $ Update.createPackageIndex "cardano" "" "" Nothing
          withReadWritePool env.pool $ Update.createPackageIndex "mlabs" "" "" Nothing
          password <- liftIO $ Sel.hashText "foobar2000"
          templateUser <- mkUser $ UserCreationForm "hackage-user" "tech@flora.pm" password
          withReadWritePool env.pool $ Update.insertUser templateUser
          importAllPackages env.pool
          getFixtures
      )
      env
      importMetrics
  spec <- traverse (\comp -> runTestEff comp env importMetrics) (specs fixtures)
  withArgs tastyArgs $
    defaultMain $
      testGroup "Flora Tests" spec
  where
    parser = (,) <$> configFileParser "flora_test.kdl" <*> many (strArgument mempty)

specs :: RequireCallStack => Fixtures -> [TestEff TestTree]
specs fixtures =
  [ AdvisorySpec.spec
  , BlobSpec.spec
  , CabalSpec.spec
  , CategorySpec.spec
  , ConfigSpec.spec
  , FeedSpec.spec
  , ImportSpec.spec
  , NoThunksSpec.spec
  , OpenApiSpec.spec
  , PackageGroupSpec.spec
  , PackageSpec.spec
  , SchedulerSpec.spec
  , SearchSpec.spec
  , TemplateSpec.spec
  , UserSpec.spec fixtures
  , VersionMultirangeSpec.spec
  ]

cleanUp :: (IOE :> es, WriteDB :> es) => Eff es ()
cleanUp = do
  void $ execute "DELETE FROM blob_relations" ()
  void $ execute "DELETE FROM package_categories" ()
  void $ execute "DELETE FROM categories" ()
  void $ execute "DELETE FROM persistent_sessions" ()
  void $ execute "DELETE FROM downloads" ()
  void $ execute "DELETE FROM requirements" ()
  void $ execute "DELETE FROM system_requirements" ()
  void $ execute "DELETE FROM system_libraries" ()
  void $ execute "DELETE FROM package_components" ()
  void $ execute "DELETE FROM affected_version_ranges" ()
  void $ execute "DELETE FROM affected_packages" ()
  void $ execute "DELETE FROM security_advisories" ()
  void $ execute "DELETE FROM releases" ()
  void $ execute "DELETE FROM package_group_packages" ()
  void $ execute "DELETE FROM package_groups" ()
  void $ execute "DELETE FROM package_feeds" ()
  void $ execute "DELETE FROM package_maintainers" ()
  void $ execute "DELETE FROM packages" ()
  void $ execute "DELETE FROM index_dependencies" ()
  void $ execute "DELETE FROM user_organisation" ()
  void $ execute "DELETE FROM package_uploaders" ()
  void $ execute "DELETE FROM package_indexes" ()
  void $ execute "DELETE FROM users" ()
  void $ execute "DELETE FROM package_jobs" ()
  void $ execute "DELETE FROM package_jobs_dlq" ()
  void $ execute "DELETE FROM package_jobs_groups" ()
  void $ execute "DELETE FROM package_jobs_results" ()
