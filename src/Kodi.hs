{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Kodi
  ( playerOpen,
    playerOpenDirectory,
    playerGoToNext,
    getActivePlayersRequest,
    ActivePlayer (..),
  )
where

import Data.Aeson
import Data.Text (Text (..))
import qualified Data.Text as T
import GHC.Generics

-- https://kodi.wiki/view/JSON-RPC_API/v8
-- Simple structure of kodi jsonrpc message to open a given file
data JsonRPCItem
  = JsonRPCDirectoryItem
      { directory :: Text,
        recursive :: Bool
      }
  | JsonRPCFileItem
      { file :: Text
      }
  deriving (Generic, Show)

--
data JsonRPCParams = JsonRPCParams
  { item :: JsonRPCItem
  }
  deriving (Generic, Show)

data JsonRPC = JsonRPC
  { jsonrpc :: Text,
    identity :: Text,
    method :: Text,
    params :: JsonRPCParams
  }
  deriving (Generic, Show)

instance ToJSON JsonRPCItem where
  toJSON = genericToJSON defaultOptions {sumEncoding = UntaggedValue}

instance ToJSON JsonRPCParams

fieldRenames :: String -> String
fieldRenames "identity" = "id"
fieldRenames name = name

instance ToJSON JsonRPC where
  toJSON = genericToJSON defaultOptions {sumEncoding = UntaggedValue, fieldLabelModifier = fieldRenames}

--'{"jsonrpc":"2.0","id":"1","method":"Player.Open","params":{"item":{"file":"url of file to play"}}}'
playerOpen :: Text -> JsonRPC
playerOpen url =
  JsonRPC
    { jsonrpc = "2.0",
      identity = "1",
      method = "Player.Open",
      params =
        JsonRPCParams
          { item =
              JsonRPCFileItem
                { file = url
                }
          }
    }

-- [{"jsonrpc":"2.0","method":"Player.PlayPause","params":[0,"toggle"],"id":43}]
playerOpenDirectory :: Text -> JsonRPC
playerOpenDirectory dir =
  JsonRPC
    { jsonrpc = "2.0",
      identity = "1",
      method = "Player.Open",
      params =
        JsonRPCParams
          { item =
              JsonRPCDirectoryItem
                { directory = dir,
                  recursive = True
                }
          }
    }

-- {"jsonrpc":"2.0","method":"Player.GoTo","params":{"playerid":1,"to":"next"},"id":"1"}
-- The playerid must be the one that is currently active (0=audio, 1=video,
-- 2=pictures), which is why Main.hs asks Player.GetActivePlayers first.
playerGoToNext :: Int -> Value
playerGoToNext pid =
  object
    [ "jsonrpc" .= ("2.0" :: Text),
      "id" .= ("1" :: Text),
      "method" .= ("Player.GoTo" :: Text),
      "params"
        .= object
          [ "playerid" .= pid,
            "to" .= ("next" :: Text)
          ]
    ]

-- Result of Player.GetActivePlayers, e.g. [{"playerid":1,"type":"video",...}]
data ActivePlayer = ActivePlayer
  { playerid :: Int
  }
  deriving (Generic, Show, Eq)

instance FromJSON ActivePlayer

-- {"jsonrpc":"2.0","method":"Player.GetActivePlayers","id":"1"}
getActivePlayersRequest :: Value
getActivePlayersRequest =
  object
    [ "jsonrpc" .= ("2.0" :: Text),
      "id" .= ("1" :: Text),
      "method" .= ("Player.GetActivePlayers" :: Text)
    ]
