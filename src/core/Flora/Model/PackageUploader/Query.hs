{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}

module Flora.Model.PackageUploader.Query
  ( getPackageUploaderById
  , getPackageUploaderByUsernameAndIndex
  , getPackageUploaderIdByUsernameAndIndex
  ) where

import Data.Text
import Database.PostgreSQL.Entity
import Database.PostgreSQL.Entity.Internal.QQ (field)
import Database.PostgreSQL.Simple (Only (..), Query)
import Effectful

import Flora.Database
import Flora.Model.PackageIndex.Query qualified as Query
import Flora.Model.PackageIndex.Types
import Flora.Model.PackageUploader.Types

getPackageUploaderById
  :: (IOE :> es, ReadDB :> es)
  => PackageUploaderId
  -> Eff es (Maybe PackageUploader)
getPackageUploaderById packageUploaderId = do
  mDao :: Maybe PackageUploaderDAO <- queryOne (_selectWhere @PackageUploaderDAO [primaryKey @PackageUploaderDAO]) (Only packageUploaderId)
  case mDao of
    Nothing -> pure Nothing
    Just dao -> do
      mPackageIndex <- Query.getPackageIndexById dao.packageIndexId
      case mPackageIndex of
        Nothing -> pure Nothing
        Just packageIndex ->
          pure
            $ Just
            $ PackageUploader
              { packageUploaderId = dao.packageUploaderId
              , username = dao.username
              , packageIndex = packageIndex
              , userId = dao.userId
              }

getPackageUploaderByUsernameAndIndex
  :: (IOE :> es, ReadDB :> es)
  => Text
  -> PackageIndexId
  -> Eff es (Maybe PackageUploader)
getPackageUploaderByUsernameAndIndex username packageIndexId = do
  mDao :: Maybe PackageUploaderDAO <- queryOne q (username, packageIndexId)
  case mDao of
    Nothing -> pure Nothing
    Just dao -> do
      mPackageIndex <- Query.getPackageIndexById dao.packageIndexId
      case mPackageIndex of
        Nothing -> pure Nothing
        Just packageIndex ->
          pure
            $ Just
            $ PackageUploader
              { packageUploaderId = dao.packageUploaderId
              , username = dao.username
              , packageIndex = packageIndex
              , userId = dao.userId
              }
  where
    q = selectByUsernameAndIndex

-- | Just the id, skipping the 'PackageIndex' lookup that assembling a whole
-- 'PackageUploader' needs. The import path resolves an uploader per cabal file
-- and only ever wants the key.
getPackageUploaderIdByUsernameAndIndex
  :: (IOE :> es, ReadDB :> es)
  => Text
  -> PackageIndexId
  -> Eff es (Maybe PackageUploaderId)
getPackageUploaderIdByUsernameAndIndex username packageIndexId = do
  mDao :: Maybe PackageUploaderDAO <- queryOne selectByUsernameAndIndex (username, packageIndexId)
  pure $ fmap (.packageUploaderId) mDao

selectByUsernameAndIndex :: Query
selectByUsernameAndIndex =
  _selectWhere @PackageUploaderDAO
    [ [field| username |]
    , [field| package_index_id |]
    ]
