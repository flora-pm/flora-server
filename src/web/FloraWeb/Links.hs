module FloraWeb.Links where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word
import Distribution.Version (Version)
import Servant.API
import Servant.Client
import Servant.Links qualified as Links

import Data.Positive
import Distribution.Orphans ()
import Flora.Environment.Env
import Flora.Model.Package.Types
import Flora.Model.PackageGroup.Types
import FloraWeb.Feed.Routes qualified as Feed
import FloraWeb.Pages.Routes qualified as Pages
import FloraWeb.Pages.Routes.Admin qualified as Admin
import FloraWeb.Pages.Routes.Admin.Groups qualified as Groups
import FloraWeb.Pages.Routes.Categories qualified as Categories
import FloraWeb.Pages.Routes.Packages qualified as Packages
import FloraWeb.Pages.Routes.Search qualified as Search
import FloraWeb.Pages.Routes.Sessions qualified as Sessions
import FloraWeb.Pages.Routes.Settings qualified as Settings
import FloraWeb.Routes qualified as Routes

links :: Routes.Routes (Links.AsLink Link)
links = Links.allFieldLinks

pageLinks :: Pages.Routes' (Links.AsLink Link)
pageLinks = links // (.pages)

renderLink :: Link -> Text
renderLink l =
  "/" <> Text.replace "%40" "@" (toUrlPiece l)

staticLink :: Text -> Text
staticLink file = renderLink (links // (.assets)) <> "/" <> file

renderAbsoluteLink
  :: DeploymentEnv
  -> Bool
  -> Text
  -> Word16
  -> Text
  -> Text
renderAbsoluteLink environment https domain httpPort link =
  let scheme = if https then "https" else "http"
      port = case environment of
        Production -> ""
        _ -> ":" <> Text.show httpPort
      base = scheme <> "://" <> domain <> port
   in base <> link

namespaceLink :: Namespace -> Positive Word -> Link
namespaceLink namespace pageNumber =
  pageLinks
    // (.packages)
    // (.showNamespace)
      /: namespace
      /: Just pageNumber

packageLink :: Namespace -> PackageName -> Link
packageLink namespace packageName =
  pageLinks
    // (.packages)
    // (.showPackage)
      /: namespace
      /: packageName

packageVersionLink :: Namespace -> PackageName -> Version -> Link
packageVersionLink namespace packageName version =
  pageLinks
    // (.packages)
    // (.showVersion)
      /: namespace
      /: packageName
      /: version

packageVersionChangelog :: Namespace -> PackageName -> Version -> Link
packageVersionChangelog namespace packageName version =
  pageLinks
    // (.packages)
    // (.showVersionChangelog)
      /: namespace
      /: packageName
      /: version

packageIndexLink :: Positive Word -> Link
packageIndexLink pageNumber =
  pageLinks
    // (.packages)
    // (.index)
      /: Just pageNumber

packageSearchLink :: Text -> Positive Word -> Link
packageSearchLink search pageNumber =
  pageLinks
    // (.search)
    // (.displaySearch)
      /: Just search
      /: Just pageNumber

packageDependencies :: Namespace -> PackageName -> Version -> Link
packageDependencies namespace packageName version =
  pageLinks
    // (.packages)
    // (.showVersionDependencies)
      /: namespace
      /: packageName
      /: version

packageDependents
  :: Namespace
  -> PackageName
  -> Positive Word
  -> Maybe Text
  -> Link
packageDependents namespace packageName pageNumber search =
  pageLinks
    // (.packages)
    // (.showDependents)
      /: namespace
      /: packageName
      /: Just pageNumber
      /: search

packageVersions :: Namespace -> PackageName -> Link
packageVersions namespace packageName =
  pageLinks
    // (.packages)
    // (.listVersions)
      /: namespace
      /: packageName

packageSecurity :: Namespace -> PackageName -> Link
packageSecurity namespace packageName =
  pageLinks
    // (.packages)
    // (.showPackageSecurity)
      /: namespace
      /: packageName

homeLink :: Link
homeLink = pageLinks // (.home)

aboutLink :: Link
aboutLink = pageLinks // (.about)

searchLink :: Link
searchLink =
  pageLinks
    // (.search)
    // (.displaySearch)
      /: Nothing
      /: Nothing

categoriesLink :: Link
categoriesLink = pageLinks // (.categories) // (.index)

categoryLink :: Text -> Link
categoryLink slug = pageLinks // (.categories) // (.show) /: slug

adminLink :: Link
adminLink = pageLinks // (.admin) // (.index)

adminFetchMetadataLink :: Link
adminFetchMetadataLink = pageLinks // (.admin) // (.fetchMetadata)

adminArbiterLink :: Link
adminArbiterLink = pageLinks // (.admin) // (.arbiterUi)

adminGroupsLink :: Link
adminGroupsLink = pageLinks // (.admin) // (.groups) // (.index)

adminNewGroupLink :: Link
adminNewGroupLink = pageLinks // (.admin) // (.groups) // (.addGroup)

adminGroupLink :: PackageGroupId -> Link
adminGroupLink groupId = pageLinks // (.admin) // (.groups) // (.showGroup) /: groupId

adminDeleteGroupLink :: PackageGroupId -> Link
adminDeleteGroupLink groupId = pageLinks // (.admin) // (.groups) // (.deleteGroup) /: groupId

adminAddPackageToGroupLink :: PackageGroupId -> Link
adminAddPackageToGroupLink groupId = pageLinks // (.admin) // (.groups) // (.addPackageToGroup) /: groupId

adminRemovePackageFromGroupLink :: PackageGroupId -> PackageId -> Link
adminRemovePackageFromGroupLink groupId packageId =
  pageLinks
    // (.admin)
    // (.groups)
    // (.removePackageFromGroup)
      /: groupId
      /: packageId

newSessionLink :: Link
newSessionLink = pageLinks // (.sessions) // (.new)

createSessionLink :: Link
createSessionLink = pageLinks // (.sessions) // (.create)

deleteSessionLink :: Link
deleteSessionLink = pageLinks // (.sessions) // (.delete)

settingsLink :: Link
settingsLink = pageLinks // (.settings) // (.index)

securitySettingsLink :: Link
securitySettingsLink = pageLinks // (.settings) // (.getSecuritySettings)

twoFactorSettingsLink :: Link
twoFactorSettingsLink = pageLinks // (.settings) // (.getTwoFactorSettings)

twoFactorSetupLink :: Link
twoFactorSetupLink = pageLinks // (.settings) // (.postTwoFactorSetup)

twoFactorDeleteLink :: Link
twoFactorDeleteLink = pageLinks // (.settings) // (.deleteTwoFactorSetup)

feedAtomLink :: Link
feedAtomLink = links // (.feed) // (.feed) /: []

feedSearchLink :: Link
feedSearchLink = links // (.feed) // (.searchPackage)

openSearchLink :: Link
openSearchLink = links // (.openSearch)

liveReloadLink :: Link
liveReloadLink = links // (.livereload)

packageTarballLink :: Namespace -> PackageName -> Version -> Text -> Link
packageTarballLink namespace packageName version tarball =
  pageLinks
    // (.packages)
    // (.getTarball)
      /: namespace
      /: packageName
      /: version
      /: tarball
