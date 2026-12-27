module Main (main) where

{-
Test of the Data.Flow.Zio dealer, running outside of any engine.
Streams serialized 'Payload's of simulated data to a zio-router.

  usage: zio-dealer <uniqueID> [<endpoint>]
-}

import Codec.Serialise (serialise)
import Data.ByteString.Lazy qualified as BL
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)

import Data.Flow.Zio
  ( Message (..)
  , NameID (NameID)
  , Payload (Payload)
  , dealerForever
  , newSequence
  , uniqueIDFromString
  )
import SimDatum (SimulatedDatum (..))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  (uid, endpoint) <- case args of
    [u] -> pure (u, "tcp://localhost:5555")
    [u, e] -> pure (u, e)
    _ -> do
      hPutStrLn stderr "usage: zio-dealer <uniqueID> [<endpoint>]"
      exitFailure
  dealerID <- either (die . ("zio-dealer: " <>)) pure (uniqueIDFromString uid)
  dealerForever endpoint dealerID (produce uid) handle
 where
  produce uid i = do
    sq <- newSequence
    let datum = SimDat (getDatum i)
    putStrLn $ "Sending datum " <> show i <> ": " <> show datum
    pure $ BL.toStrict (serialise (Payload (NameID uid) sq datum))

  -- 'Start' never reaches here: dealerForever answers it itself.
  handle Ack = pure ()
  handle msg = putStrLn $ "Received: " <> show msg

-- | Generate some data to be streamed.
getDatum :: Int -> [Double]
getDatum i = [sin (fromIntegral (i + k) / 10) | k <- [0 .. 3]]
