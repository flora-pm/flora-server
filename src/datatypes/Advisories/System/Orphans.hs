{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Advisories.System.Orphans where

import Control.DeepSeq
import Data.Aeson (camelTo2)
import Data.Aeson.TH
import Data.Text (Text)
import Data.Text qualified as Text
import Database.PostgreSQL.Simple.FromField
import Database.PostgreSQL.Simple.Newtypes
import Database.PostgreSQL.Simple.ToField
import Security.Advisories.Core.Advisory

$(deriveJSON defaultOptions{fieldLabelModifier = camelTo2 '_'} ''OS)
$(deriveJSON defaultOptions{fieldLabelModifier = camelTo2 '_'} ''Architecture)

deriving via (Aeson OS) instance ToField OS

deriving via (Aeson OS) instance FromField OS

deriving via (Aeson Architecture) instance ToField Architecture

deriving via (Aeson Architecture) instance FromField Architecture

instance NFData Architecture where
  rnf a = seq a ()

instance NFData OS where
  rnf a = seq a ()

instance NFData GHCComponent where
  rnf a = seq a ()

instance ToField GHCComponent where
  toField = toField . ghcComponentToText

instance FromField GHCComponent where
  fromField f dat = do
    rawField <- fromField @Text f dat
    case ghcComponentFromText rawField of
      Just ghcComponent -> pure ghcComponent
      Nothing ->
        returnError ConversionFailed f
          $ Text.unpack
          $ "Conversion error: Expected GHC component to be one of "
            <> Text.intercalate ", " (ghcComponentToText <$> [minBound .. maxBound])
            <> ", but instead got "
            <> rawField
