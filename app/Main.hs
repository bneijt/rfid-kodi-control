{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Configuration
-- import Data.Yaml

import Control.Monad.IO.Class
import Data.Aeson
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust, listToMaybe)
import qualified Data.Text as T
import GHC.Generics
import Kodi
import Lib
import Network.HTTP.Req
import System.IO
import System.Random (randomRIO)
import Text.URI (URI)
import qualified Text.URI as URI

callKodi :: ToJSON a => T.Text -> a -> IO ()
callKodi kodiHost payload = do
  uri <- URI.mkURI kodiHost
  let location = fromJust $ useHttpURI uri

  -- print location
  runReq defaultHttpConfig $ do
    r <-
      req
        POST
        (fst location)
        (ReqBodyJson payload)
        bsResponse
        (snd location)
    liftIO $ print (responseBody r :: B.ByteString)

-- Ask Kodi which player is active; Player.GoTo needs that id (0=audio, 1=video).
activePlayerId :: T.Text -> IO (Maybe Int)
activePlayerId kodiHost = do
  uri <- URI.mkURI kodiHost
  let location = fromJust $ useHttpURI uri
  r <-
    runReq defaultHttpConfig $
      req
        POST
        (fst location)
        (ReqBodyJson getActivePlayersRequest)
        jsonResponse
        (snd location)
  return (playerid <$> listToMaybe (responseBody r))

randomPick :: [a] -> IO a
randomPick l = (l !!) <$> randomRIO (0, length l - 1)

-- Re-scanning the card of the currently playing folder should advance to the next
-- item instead of restarting that folder. Any other scan resets the tracking.
action :: IORef (Maybe String) -> Configuration -> String -> IO ()
action lastFolder config actionName =
  case Map.lookup actionName (actions config) of
    Nothing -> do
      putStrLn ("Action not found in configuration: " ++ actionName)
      hFlush stdout
    Just playUrls -> do
      playUrl <- randomPick playUrls
      previous <- readIORef lastFolder
      let isDirectory = T.isSuffixOf "/" (T.pack playUrl)
          payload
            | isDirectory = playerOpenDirectory (T.pack playUrl)
            | otherwise = playerOpen (T.pack playUrl)
      if isDirectory && previous == Just actionName
        then do
          active <- activePlayerId (T.pack $ kodi config)
          case active of
            Just pid -> do
              putStrLn (actionName ++ " -> next")
              callKodi (T.pack $ kodi config) (playerGoToNext pid)
            Nothing -> do
              -- Playback already stopped: nothing to advance, restart the folder.
              putStrLn (actionName ++ " -> " ++ playUrl ++ " (nothing playing)")
              callKodi (T.pack $ kodi config) payload
        else do
          putStrLn (actionName ++ " -> " ++ playUrl)
          callKodi (T.pack $ kodi config) payload
          writeIORef lastFolder (if isDirectory then Just actionName else Nothing)
      hFlush stdout


main = do
  config <- loadConfiguration
  lastFolder <- newIORef Nothing
  putStrLn $ "Loaded " ++ show (length (actions config)) ++ " actions from configuration"
  openAndReadFrom (device config) (action lastFolder config)
