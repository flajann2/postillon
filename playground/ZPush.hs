module Main (main) where

{-
Test of the Data.Flow.Zio pusher. Hands out serialized 'Payload's of
simulated data, each to one of the zio-pulls, and waits while there is none.

  usage: zio-push [<endpoint>]
-}

import Codec.Serialise (serialise)
import Control.Concurrent (threadDelay)
import Data.ByteString.Lazy qualified as BL
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Data.Flow.Zio
  ( Attach (Bind)
  , NameID (NameID)
  , Payload (Payload)
  , newSequence
  , pushForever
  )
import SimDatum (SimulatedDatum (..))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let endpoint = case args of
        (e : _) -> e
        [] -> "tcp://*:5559"
  putStrLn $ "zio-push handing out work on " <> endpoint
  pushForever (Bind endpoint) produce
 where
  produce i = do
    threadDelay 250000 -- only to keep the output readable
    sq <- newSequence
    let datum = SimDat [fromIntegral (i + k) | k <- [0 .. 3]] :: SimulatedDatum Double
    putStrLn $ "Pushing " <> show i <> ": " <> show datum
    pure $ BL.toStrict (serialise (Payload (NameID "zio-push") sq datum))
