module Main (main) where

{-
Test of the Data.Flow.Zio router. Receives serialized 'Payload's of
simulated data from any number of zio-dealers.

  usage: zio-router [<endpoint>]
-}

import Data.ByteString (ByteString)
import Data.Serialize (decode)
import System.Environment (getArgs)
import System.IO (BufferMode(..)
                 , hSetBuffering
                 , stdout)

import Data.Flow.Zio
    ( UniqueID(..)
    , routerForever
    , Payload(Payload)
    , NameID(NameID) )

import SimDatum ( SimulatedDatum )

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let endpoint = case args of
        (e:_) -> e
        []    -> "tcp://*:5555"
  putStrLn $ "zio-router listening on " <> endpoint
  routerForever endpoint 100 handle
  where
    handle :: (UniqueID, ByteString) -> IO ()
    handle (UniqueID uid, bytes) =
      case decode bytes :: Either String (Payload (SimulatedDatum Double)) of
        Right (Payload (NameID nid) sq datum) ->
          putStrLn $ uid <> " [" <> nid <> " " <> show sq <> "]: " <> show datum
        Right other -> putStrLn $ uid <> ": " <> show other
        Left err    -> putStrLn $ uid <> ": undecodable payload (" <> err <> ")"
