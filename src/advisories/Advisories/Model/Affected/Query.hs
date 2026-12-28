{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}

module Advisories.Model.Affected.Query (getAffectedPackagesByAdvisoryId, getAdvisoryPreviewsByPackageId, searchInAdvisories, countAdvisorySearchResults) where

import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Database.PostgreSQL.Entity
import Database.PostgreSQL.Entity.Types (field)
import Database.PostgreSQL.Simple.SqlQQ
import Database.PostgreSQL.Simple.Types
import Effectful

import Advisories.HsecId.Orphans ()
import Advisories.Model.Advisory.Types
import Advisories.Model.Affected.Types
import Flora.Database
import Flora.Model.Package.Types

getAffectedPackagesByAdvisoryId
  :: (IOE :> es, ReadDB :> es)
  => AdvisoryId
  -> Eff es (Vector AffectedPackageDAO)
getAffectedPackagesByAdvisoryId advisoryId =
  Vector.fromList <$> query (_selectWhere @AffectedPackageDAO [[field| advisory_id |]]) (Only advisoryId)

advisoryPreviewSource :: Query
advisoryPreviewSource =
  [sql|
FROM security_advisories AS s0
     INNER JOIN affected_packages AS a1 ON s0.advisory_id = a1.advisory_id
     INNER JOIN affected_version_ranges AS a2 ON a1.affected_package_id = a2.affected_package_id
     LEFT JOIN packages AS p3
       ON p3.status = ?
      AND ( (p3.namespace = a1.namespace AND p3.name = a1.affected_component)
         OR (a1.component_kind = ? AND p3.namespace = ? AND p3.name = ?)
          )
  |]

advisoryPreviewSourceParams :: (PackageStatus, ComponentKind, Namespace, PackageName)
advisoryPreviewSourceParams = (FullyImportedPackage, GHCComponentKind, ghcPackageNamespace, ghcPackageName)

getAdvisoryPreviewsByPackageId :: (IOE :> es, ReadDB :> es) => PackageId -> Eff es (Vector PackageAdvisoryPreview)
getAdvisoryPreviewsByPackageId packageId =
  Vector.fromList
    <$> query
      ( [sql|
SELECT s0.hsec_id
     , a1.component_kind
     , a1.namespace
     , a1.affected_component
     , p3.package_id
     , s0.summary
     , CASE
         WHEN a2.fixed_version IS NULL
           THEN FALSE
         ELSE TRUE
       END as fixed
     , s0.published
     , a1.cvss
  |]
          <> " "
          <> advisoryPreviewSource
          <> " "
          <> [sql|
WHERE p3.package_id = ?
GROUP BY s0.hsec_id, a1.component_kind, a1.namespace, a1.affected_component, p3.package_id, s0.summary, fixed, s0.published, a1.cvss
  |]
      )
      (advisoryPreviewSourceParams :. Only packageId)

searchInAdvisories :: (IOE :> es, ReadDB :> es) => (Word, Word) -> Text -> Eff es (Vector PackageAdvisoryPreview)
searchInAdvisories (offset, limit) searchTerm =
  Vector.fromList
    <$> query
      searchAdvisoriesQuery
      (Only searchTerm :. advisoryPreviewSourceParams :. (searchTerm, offset, limit))

advisorySearchRows :: Query
advisorySearchRows =
  [sql|
  SELECT s0.hsec_id
       , a1.component_kind
       , a1.namespace
       , a1.affected_component
       , p3.package_id
       , s0.summary
       , CASE
           WHEN a2.fixed_version IS NULL
             THEN FALSE
           ELSE TRUE
         END as fixed
       , s0.published
       , a1.cvss
       , word_similarity(s0.summary, ?) as rating
  |]
    <> " "
    <> advisoryPreviewSource
    <> " "
    <> [sql|
  WHERE ? <% s0.summary
  GROUP BY s0.hsec_id, a1.component_kind, a1.namespace, a1.affected_component, p3.package_id, s0.summary, fixed, s0.published, a1.cvss, rating
  |]

searchAdvisoriesQuery :: Query
searchAdvisoriesQuery =
  [sql| WITH results AS ( |]
    <> " "
    <> advisorySearchRows
    <> " "
    <> [sql|
  ORDER BY rating desc, s0.summary asc
  OFFSET ?
  LIMIT ?
)

SELECT r0.hsec_id
     , r0.component_kind
     , r0.namespace
     , r0.affected_component
     , r0.package_id
     , r0.summary
     , r0.fixed
     , r0.published
     , r0.cvss
FROM results as r0
  |]

countAdvisorySearchResults :: (IOE :> es, ReadDB :> es) => Text -> Eff es Word
countAdvisorySearchResults searchTerm =
  queryCount
    countAdvisorySearchResultsQuery
    (Only searchTerm :. advisoryPreviewSourceParams :. Only searchTerm)

countAdvisorySearchResultsQuery :: Query
countAdvisorySearchResultsQuery =
  [sql| SELECT COUNT(*) FROM ( |] <> " " <> advisorySearchRows <> " " <> [sql| ) AS r0 |]
