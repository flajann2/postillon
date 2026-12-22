module Main (main) where

{-
Test of the Data.Flow.Zio dealer, running outside of any engine.
Streams serialized 'Payload's of simulated data to a zio-router.

  usage: zio-dealer <uniqueID> [<endpoint>]
-}

import qualified Data.ByteString.Char8 as CS
import Data.Serialize (encode)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode(..), hPutStrLn, hSetBuffering, stderr, stdout)

import Data.Flow.Zio
import SimDatum

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  (uid, endpoint) <- case args of
    [u]    -> pure (u, "tcp://localhost:5555")
    [u, e] -> pure (u, e)
    _      -> do
      hPutStrLn stderr "usage: zio-dealer <uniqueID> [<endpoint>]"
      exitFailure
  dealerForever endpoint (UniqueID uid) (produce uid) handle
  where
    produce uid i = do
      sq <- newSequence
      let datum = SimDat (getDatum i)
      putStrLn $ "Sending datum " <> show i <> ": " <> show datum
      pure $ encode (Payload (NameID uid) sq datum)

    handle msg
      | msg == pACK = pure ()
      | otherwise   = CS.putStrLn $ CS.pack "Received: " <> msg

-- | Generate some data to be streamed.
getDatum :: Int -> [Double]
getDatum i = [ sin (fromIntegral (i + k) / 10) | k <- [0 .. 3] ]
