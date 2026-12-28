module Advisories.Model.Affected.Types where

import Control.DeepSeq
import Data.Aeson
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display
import Data.Text.Encoding
import Data.Time (UTCTime)
import Data.UUID (UUID)
import Data.Vector (Vector)
import Database.PostgreSQL.Entity.Types hiding (field)
import Database.PostgreSQL.Simple (ToRow)
import Database.PostgreSQL.Simple.FromField
import Database.PostgreSQL.Simple.FromRow
import Database.PostgreSQL.Simple.Newtypes
import Database.PostgreSQL.Simple.ToField
import Distribution.Types.Version
import Distribution.Types.VersionRange (VersionRange)
import GHC.Generics
import Security.Advisories.Core.Advisory (Architecture, GHCComponent (..), OS, ghcComponentToText)
import Security.Advisories.Core.HsecId
import Security.CVSS (CVSS)

import Advisories.AffectedVersionRange.Orphans ()
import Advisories.CVSS.Orphans ()
import Advisories.Model.Advisory.Types
import Advisories.System.Orphans ()
import Database.PostgreSQL.Simple.Orphans ()
import Distribution.Orphans.ConfVar ()
import Distribution.Orphans.Version ()
import Flora.Model.Package.Types

newtype AffectedPackageId = AffectedPackageId {getAffectedPackageId :: UUID}
  deriving stock (Generic, Show)
  deriving
    (Eq, FromField, FromJSON, NFData, Ord, ToField, ToJSON)
    via UUID

data ComponentKind
  = RepositoryPackageKind
  | GHCComponentKind
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (NFData)

componentKindToText :: ComponentKind -> Text
componentKindToText RepositoryPackageKind = "repository_package"
componentKindToText GHCComponentKind = "ghc_component"

parseComponentKind :: ByteString -> Maybe ComponentKind
parseComponentKind "repository_package" = Just RepositoryPackageKind
parseComponentKind "ghc_component" = Just GHCComponentKind
parseComponentKind _ = Nothing

instance FromField ComponentKind where
  fromField f Nothing = returnError UnexpectedNull f ""
  fromField _ (Just bs) | Just kind <- parseComponentKind bs = pure kind
  fromField f (Just bs) =
    returnError ConversionFailed f $
      Text.unpack $
        "Conversion error: Expected component kind to be one of "
          <> Text.intercalate ", " (componentKindToText <$> [minBound .. maxBound])
          <> ", but instead got "
          <> decodeUtf8 bs

instance ToField ComponentKind where
  toField = Escape . encodeUtf8 . componentKindToText

-- | A GHC component is not a package, even when a package of the same name
-- exists.
data AffectedComponent
  = AffectedRepositoryPackage Namespace PackageName (Maybe PackageId)
  | AffectedGHCComponent GHCComponent (Maybe PackageId)
  deriving stock (Generic, Show)
  deriving anyclass (NFData)

instance FromRow AffectedComponent where
  fromRow = do
    kind <- field
    case kind of
      RepositoryPackageKind -> AffectedRepositoryPackage <$> field <*> field <*> field
      GHCComponentKind -> field @(Maybe Namespace) *> (AffectedGHCComponent <$> field <*> field)

ghcPackageNamespace :: Namespace
ghcPackageNamespace = Namespace "hackage"

ghcPackageName :: PackageName
ghcPackageName = PackageName "ghc"

affectedComponentLabel :: AffectedComponent -> Text
affectedComponentLabel (AffectedRepositoryPackage namespace packageName _) =
  display namespace <> "/" <> display packageName
affectedComponentLabel (AffectedGHCComponent ghcComponent _) =
  "GHC: " <> ghcComponentToText ghcComponent

affectedComponentPackage :: AffectedComponent -> Maybe (Namespace, PackageName)
affectedComponentPackage (AffectedRepositoryPackage namespace packageName packageId) =
  (namespace, packageName) <$ packageId
affectedComponentPackage (AffectedGHCComponent _ packageId) =
  (ghcPackageNamespace, ghcPackageName) <$ packageId

data AffectedPackageDAO = AffectedPackageDAO
  { affectedPackageId :: AffectedPackageId
  , advisoryId :: AdvisoryId
  , packageId :: Maybe PackageId
  , cvss :: CVSS
  , architectures :: Maybe (Vector Architecture)
  , operatingSystems :: Maybe (Vector OS)
  , componentKind :: ComponentKind
  , namespace :: Maybe Text
  , affectedComponent :: Text
  , declarations :: Aeson (Vector AffectedDeclaration)
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving
    (Entity)
    via (GenericEntity '[TableName "affected_packages"] AffectedPackageDAO)

data AffectedDeclaration = AffectedDeclaration
  { canonicalPath :: Text
  , affectedRange :: VersionRange
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromJSON, NFData, ToJSON)

deriving via (Aeson AffectedDeclaration) instance ToField AffectedDeclaration

deriving via (Aeson AffectedDeclaration) instance FromField AffectedDeclaration

newtype AffectedVersionId = AffectedVersionId {getAffectedVersionId :: UUID}
  deriving stock (Generic, Show)
  deriving
    (Eq, FromField, FromJSON, NFData, Ord, ToField, ToJSON)
    via UUID

data AffectedVersionRangeDAO = AffectedVersionRangeDAO
  { affectedVersionId :: AffectedVersionId
  , affectedPackageId :: AffectedPackageId
  , introducedVersion :: Version
  , fixedVersion :: Maybe Version
  }
  deriving stock (Generic, Show)
  deriving anyclass (FromRow, NFData, ToRow)
  deriving
    (Entity)
    via (GenericEntity '[TableName "affected_version_ranges"] AffectedVersionRangeDAO)

data PackageAdvisoryPreview = PackageAdvisoryPreview
  { hsecId :: HsecId
  , component :: AffectedComponent
  , summary :: Text
  , fixed :: Bool
  , published :: UTCTime
  , cvss :: CVSS
  }
  deriving stock (Generic, Show)
  deriving anyclass (NFData)

instance FromRow PackageAdvisoryPreview where
  fromRow = PackageAdvisoryPreview <$> field <*> fromRow <*> field <*> field <*> field <*> field
