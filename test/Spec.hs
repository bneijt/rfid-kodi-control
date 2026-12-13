{-# LANGUAGE OverloadedStrings #-}

import Data.Aeson
import Data.Text (Text (..))
import Kodi
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "Json RPC kodi instances" $ do
    it "encode playerOpen correctly" $ do
      (eitherDecode (encode (playerOpen "url of file to play")) :: Either String Value)
        `shouldBe` Right
          ( object
              [ "jsonrpc" .= ("2.0" :: Text),
                "id" .= ("1" :: Text),
                "method" .= ("Player.Open" :: Text),
                "params"
                  .= object
                    [ "item"
                        .= object
                          [ "file" .= ("url of file to play" :: Text)
                          ]
                    ]
              ]
          )
    it "encode playerGoToNext correctly" $ do
      (eitherDecode (encode (playerGoToNext 1)) :: Either String Value)
        `shouldBe` Right
          ( object
              [ "jsonrpc" .= ("2.0" :: Text),
                "id" .= ("1" :: Text),
                "method" .= ("Player.GoTo" :: Text),
                "params"
                  .= object
                    [ "playerid" .= (1 :: Int),
                      "to" .= ("next" :: Text)
                    ]
              ]
          )
    it "decode the Player.GetActivePlayers result" $ do
      (eitherDecode "[{\"playerid\":1,\"type\":\"video\"}]" :: Either String [ActivePlayer])
        `shouldBe` Right [ActivePlayer 1]
