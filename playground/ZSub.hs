module Main (main) where

{-
Test of the Data.Flow.Zio subscriber. Receives serialized 'Payload's of
simulated data from a zio-pub, on the topics that start with <topic>, or on
all of them.

  usage: zio-sub [<topic> [<endpoint>]]
-}

import Codec.Serialise (DeserialiseFailure, deserialiseOrFail)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Data.Flow.Zio (Payload, subForever)
import SimDatum (SimulatedDatum)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let (topic, endpoint) = case args of
        (t : e : _) -> (t, e)
        [t] -> (t, "tcp://localhost:5558")
        [] -> ("", "tcp://localhost:5558")
  subForever endpoint [BC.pack topic] $ \(about, bytes) ->
    putStrLn $ BC.unpack about <> ": " <> either show show (decodePayload bytes)

-- | Decode a CBOR payload of simulated data.
decodePayload :: ByteString -> Either DeserialiseFailure
                 (Payload (SimulatedDatum Double))
decodePayload = deserialiseOrFail . BL.fromStrict
