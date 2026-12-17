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

getPackageReadme :: Maybe Text -> VersionedPackage -> ClientM ImportedDocument
getPackageReadme path versionedPackage =
  fmap (classifyTextResponse path) $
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

getPackageChangelog :: Maybe Text -> VersionedPackage -> ClientM ImportedDocument
getPackageChangelog path versionedPackage =
  fmap (classifyTextResponse path) $
    hackageClient
      // (.withPackage)
        /: versionedPackage
      // (.getChangelog)

classifyTextResponse :: Maybe Text -> HackageTextResponse -> ImportedDocument
classifyTextResponse path response
  | isHtmlResponse response = RenderedHtml body
  | maybe True isMarkdown path = MarkdownSource body
  | otherwise = PlainTextSource body
  where
    isMarkdown :: Text -> Bool
    isMarkdown name = ".md" `isSuffixOf` toLower name || ".markdown" `isSuffixOf` toLower name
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
