{-# LANGUAGE DeriveGeneric #-}

module Smos.Report.Agenda.Types where

import Data.Validity
import GHC.Generics (Generic)
import OptEnvConf

data AgendaHistoricity
  = AgendaHistoricityHistorical
  | AgendaHistoricityFuture
  deriving (Show, Generic)

instance Validity AgendaHistoricity

instance HasParser AgendaHistoricity where
  settingsParser =
    withDefault AgendaHistoricityHistorical $
      choice
        [ setting
            [ help "Select all entries",
              switch AgendaHistoricityHistorical,
              long "historical"
            ],
          setting
            [ help "Select only entries in the future",
              switch AgendaHistoricityFuture,
              long "future"
            ]
        ]
