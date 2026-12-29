{-# LANGUAGE OverloadedStrings #-}

{- | Tests of pub/sub and push/pull, over real ZeroMQ sockets on local TCP
ports 25560 to 25569.
-}
module Main (main) where

import Control.Concurrent (MVar, forkIO, killThread, modifyMVar_, newMVar, readMVar, threadDelay)
import Control.Exception (SomeException, bracket, displayException, try)
import Control.Monad (forM, forM_, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import System.Exit (exitFailure)
import System.Timeout (timeout)
import System.ZMQ4 qualified as Z

import Data.Flow.Zio
import Data.Flow.Zio.Socket

main :: IO ()
main = do
  results <-
    forM tests $ \(name, test) -> do
      outcome <- try (timeout 15000000 test)
      let failure = case outcome of
            Right (Just ()) -> Nothing
            Right Nothing -> Just "timed out"
            Left err -> Just (displayException (err :: SomeException))
      putStrLn $ maybe "ok    " (const "FAILED ") failure <> name <> maybe "" (": " <>) failure
      pure (failure == Nothing)
  unless (and results) exitFailure

tests :: [(String, IO ())]
tests =
  [ ("sub gets the topics it asked for, by prefix, in order", subFilters)
  , ("sub with no topics gets nothing until it subscribes", subLater)
  , ("unsubscribe stops a topic", subStops)
  , ("push deals each message to exactly one puller", pushShares)
  , ("pull collects from several pushers", pullCollects)
  , ("push waits for a puller", pushWaits)
  , ("pubForever and subForever", pubSubForever)
  , ("pushForever and pullForever, past a malformed message", pushPullForever)
  ]

subFilters :: IO ()
subFilters =
  withPub "tcp://127.0.0.1:25560" $ \pub ->
    withSub "tcp://127.0.0.1:25560" ["deck/", "ready"] $ \sub -> do
      settle pub sub "ready"
      let sent = [("deck/keys", item 1 "ACK"), ("other", item 2 ""), ("deck/dials", item 3 "\0\255"), ("deck", item 4 "")]
      mapM_ (send pub) sent
      got <- drain sub
      got `shouldBe` [Right (sent !! 0), Right (sent !! 2)]

subLater :: IO ()
subLater =
  withPub "tcp://127.0.0.1:25561" $ \pub ->
    withSub "tcp://127.0.0.1:25561" [] $ \sub -> do
      threadDelay 300000
      send pub ("a", item 0 "early")
      early <- drain sub
      early `shouldBe` []
      subscribe sub ""
      settle pub sub "ready"
      send pub ("a", item 1 "late")
      late <- drain sub
      late `shouldBe` [Right ("a", item 1 "late")]

subStops :: IO ()
subStops =
  withPub "tcp://127.0.0.1:25562" $ \pub ->
    withSub "tcp://127.0.0.1:25562" ["a", "b"] $ \sub -> do
      settle pub sub "a"
      unsubscribe sub "a"
      threadDelay 300000
      send pub ("a", item 1 "")
      send pub ("b", item 2 "")
      got <- drain sub
      got `shouldBe` [Right ("b", item 2 "")]

pushShares :: IO ()
pushShares =
  withPush (Bind "tcp://127.0.0.1:25563") $ \push ->
    withPull (Connect "tcp://127.0.0.1:25563") $ \one ->
      withPull (Connect "tcp://127.0.0.1:25563") $ \two -> do
        threadDelay 500000
        forM_ [1 .. 100] $ \i -> send push (item i "work")
        a <- drain one
        b <- drain two
        (length a, length b) `shouldBe` (50, 50)
        sort (map number (a <> b)) `shouldBe` [1 .. 100]

pullCollects :: IO ()
pullCollects =
  withPull (Bind "tcp://127.0.0.1:25564") $ \pull -> do
    forM_ [1, 2, 3] $ \i ->
      withPush (Connect "tcp://127.0.0.1:25564") $ \push -> send push (item i "result")
    got <- drain pull
    sort (map number got) `shouldBe` [1, 2, 3]

pushWaits :: IO ()
pushWaits =
  withPush (Bind "tcp://127.0.0.1:25565") $ \push -> do
    alone <- timeout 300000 (send push (item 1 ""))
    alone `shouldBe` Nothing
    withPull (Connect "tcp://127.0.0.1:25565") $ \pull -> do
      send push (item 2 "")
      got <- drain pull
      got `shouldBe` [Right (item 2 "")]

pubSubForever :: IO ()
pubSubForever = do
  seen <- newMVar []
  inBackground (pubForever "tcp://127.0.0.1:25566" 20 produce) $
    inBackground (subForever "tcp://127.0.0.1:25566" ["even"] (record seen)) $ do
      waitFor seen 5
      got <- reverse <$> readMVar seen
      let numbers = map (read . BC.unpack . snd) got :: [Int]
      map fst got `shouldBe` map (const "even") got
      zipWith (-) (drop 1 numbers) numbers `shouldBe` map (const 2) (drop 1 numbers)
 where
  produce i = pure (if even i then "even" else "odd", BC.pack (show i))

pushPullForever :: IO ()
pushPullForever = do
  seen <- newMVar []
  inBackground (pullForever (Bind "tcp://127.0.0.1:25567") (record seen)) $ do
    Z.withContext $ \ctx -> Z.withSocket ctx Z.Push $ \raw -> do
      Z.connect raw "tcp://127.0.0.1:25567"
      Z.sendMulti raw ("NONSENSE" :| ["x"])
      threadDelay 200000
    inBackground (pushForever (Connect "tcp://127.0.0.1:25567") (pure . BC.pack . show)) $ do
      waitFor seen 50
      got <- reverse <$> readMVar seen
      take 50 got `shouldBe` map (BC.pack . show) [0 .. 49 :: Int]

-- Helpers ---------------------------------------------------------------

item :: Int -> ByteString -> Message
item i body = Data (BSPayload i body)

number :: Either String Message -> Int
number (Right (Data payload)) = bsSeq payload
number other = error ("not data: " <> show other)

-- | Everything that arrives until it has been quiet for a while.
drain :: (CanReceive p) => Socket p -> IO [Either String (Envelope p Message)]
drain sock = do
  ready <- waitReadable sock 500
  if ready then (:) <$> receive sock <*> drain sock else pure []

{- | A subscription takes a moment to reach the publisher, so publish on a topic
the subscriber has until it arrives, and then read what is left of those.
-}
settle :: Socket 'Pub -> Socket 'Sub -> Topic -> IO ()
settle pub sub topic = do
  send pub (topic, Hello)
  ready <- waitReadable sub 50
  if ready then void (drain sub) else settle pub sub topic

inBackground :: IO () -> IO a -> IO a
inBackground job = bracket (forkIO job) killThread . const

record :: MVar [a] -> a -> IO ()
record seen x = modifyMVar_ seen (pure . (x :))

waitFor :: MVar [a] -> Int -> IO ()
waitFor seen n = do
  got <- readMVar seen
  unless (length got >= n) (threadDelay 20000 >> waitFor seen n)

shouldBe :: (Eq a, Show a) => a -> a -> IO ()
shouldBe got wanted =
  unless (got == wanted) $ fail ("got " <> show got <> ", wanted " <> show wanted)
