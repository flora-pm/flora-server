{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE QuasiQuotes #-}

module Advisories.Model.Advisory.Query
  ( getAdvisoryByHsecId
  ) where

import Database.PostgreSQL.Entity
import Database.PostgreSQL.Entity.Types
import Database.PostgreSQL.Simple (Only (Only))
import Effectful
import Security.Advisories.Core.HsecId

import Advisories.Model.Advisory.Types
import Flora.Database

getAdvisoryByHsecId :: (IOE :> es, ReadDB :> es) => HsecId -> Eff es (Maybe AdvisoryDAO)
getAdvisoryByHsecId hsecId = queryOne (_selectWhere @AdvisoryDAO [[field| hsec_id |]]) (Only hsecId)
