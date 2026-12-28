module Main (main) where

{-
Test of the Data.Flow.Zio router. Receives serialized 'Payload's of
simulated data from any number of zio-dealers.

  usage: zio-router [<endpoint>]
-}

import Codec.Serialise (DeserialiseFailure, deserialiseOrFail)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Data.Flow.Zio
  ( NameID (NameID)
  , Payload (Payload)
  , UniqueID
  , displayUniqueID
  , routerForever
  )
import SimDatum (SimulatedDatum)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let endpoint = case args of
        (e : _) -> e
        [] -> "tcp://*:5555"
  putStrLn $ "zio-router listening on " <> endpoint
  routerForever endpoint 100 handle
 where
  handle :: (UniqueID, ByteString) -> IO ()
  handle (dealer, bytes) =
    case decodePayload bytes of
      Right (Payload (NameID nid) sq datum) ->
        putStrLn $ uid <> " [" <> nid <> " " <> show sq <> "]: " <> show datum
      Right other -> putStrLn $ uid <> ": " <> show other
      Left err -> putStrLn $ uid <> ": undecodable payload (" <> show err <> ")"
   where
    uid = displayUniqueID dealer

-- | Decode a CBOR payload of simulated data.
decodePayload :: ByteString -> Either DeserialiseFailure
                 (Payload (SimulatedDatum Double))
decodePayload = deserialiseOrFail . BL.fromStrict
