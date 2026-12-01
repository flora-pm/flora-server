{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TypeFamilies #-}

module FloraJobs.ThirdParties.Hackage.Client where

import Control.Monad.IO.Class
import Data.ByteString.Lazy (ByteString)
import Data.Proxy
import Data.Text
import Data.Time (UTCTime)
import Data.Vector (Vector)
import Effectful (Eff, IOE, type (:>))
import Effectful.Reader.Static
import Servant.API (getResponse)
import Servant.Client

import Data.Time.Orphans ()
import Flora.Model.Package.Types
import FloraJobs.Environment
import FloraJobs.Render (ImportedDocument (..))
import FloraJobs.ThirdParties.Hackage.API

request
  :: ( IOE :> es
     , Reader FloraJobsEnv :> es
     )
  => ClientM a
  -> Eff es (Either ClientError a)
request req = do
  FloraJobsEnv{httpManager} <- ask
  let clientEnv =
        mkClientEnv
          httpManager
          BaseUrl{baseUrlScheme = Https, baseUrlHost = "hackage.haskell.org", baseUrlPort = 443, baseUrlPath = ""}
  liftIO $ runClientM req clientEnv

hackageClient :: Client ClientM HackageAPI
hackageClient = client (Proxy @HackageAPI)

listHackageUsers :: ClientM [HackageUserObject]
listHackageUsers = hackageClient // (.listUsers)

getHackageUser :: Text -> ClientM HackageUserDetailsObject
getHackageUser username = hackageClient // (.withUser) /: username // (.getUser)

getPackageTarball :: VersionedPackage -> ClientM ByteString
getPackageTarball versionedPackage =
  hackageClient
    // (.withPackage)
      /: versionedPackage
    // (.getTarball)
      /: VersionedTarball versionedPackage

getPackageReadme :: VersionedPackage -> ClientM ImportedDocument
getPackageReadme versionedPackage =
  fmap classifyTextResponse $
    hackageClient
      // (.withPackage)
        /: versionedPackage
      // (.getReadme)

getPackageUploadTime :: VersionedPackage -> ClientM UTCTime
getPackageUploadTime packageName =
  hackageClient
    // (.withPackage)
      /: packageName
    // (.getUploadTime)

getPackageChangelog :: VersionedPackage -> ClientM ImportedDocument
getPackageChangelog versionedPackage =
  fmap classifyTextResponse $
    hackageClient
      // (.withPackage)
        /: versionedPackage
      // (.getChangelog)

classifyTextResponse :: HackageTextResponse -> ImportedDocument
classifyTextResponse response
  | isHtmlResponse response = RenderedHtml body
  | otherwise = MarkdownSource body
  where
    body = getResponse response

getDeprecatedPackages :: ClientM (Vector DeprecatedPackage')
getDeprecatedPackages =
  hackageClient
    // (.packages)
    // (.getDeprecated)

getDeprecatedReleasesList :: PackageName -> ClientM HackagePreferredVersions
getDeprecatedReleasesList packageName =
  hackageClient
    // (.withPackageNameOnly)
      /: packageName
    // (.getDeprecatedReleases)

getPackageInfo :: VersionedPackage -> ClientM HackagePackageInfo
getPackageInfo versionedPackage = do
  hackageClient
    // (.withPackage)
      /: versionedPackage
    // (.getPackageInfo)

getPackageWithRevision :: VersionedPackage -> Word -> ClientM HackagePackageInfo
getPackageWithRevision versionedPackage revision =
  do
    hackageClient
    // (.withPackage)
      /: versionedPackage
    // (.getPackageWithRevision)
      /: revision

getPackageMaintainers
  :: PackageName -> ClientM HackagePackageMaintainers
getPackageMaintainers packageName =
  hackageClient
    // (.withPackageNameOnly)
      /: packageName
    // (.getMaintainers)
