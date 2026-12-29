{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

{- | Module    : Data.Flow.Zio.Socket
Description : ZeroMQ sockets that know their own pattern
Copyright   : (c) 2025 Fred Mitchell & Atomlogik
License     : MIT
Maintainer  : eltoro@atomlogik.de
Stability   : experimental
Portability : portable
-}
module Data.Flow.Zio.Socket
  ( Pattern (..)
  , Topic
  , Envelope
  , CanLink
  , Socket
  , CanSend
  , CanReceive
  , withRouter
  , withDealer
  , withPub
  , withSub
  , subscribe
  , unsubscribe
  , Attach (..)
  , withPush
  , withPull
  , send
  , receive
  , waitReadable
  ) where

import Data.ByteString (ByteString)
import Data.Kind (Constraint, Type)
import Data.List.NonEmpty (NonEmpty, (<|))
import GHC.TypeLits (ErrorMessage (..), TypeError)
import System.ZMQ4 qualified as Z

import Data.Flow.Zio.Common
  ( Endpoint
  , Message
  , UniqueID
  , fromFrames
  , mkUniqueID
  , toFrames
  , uniqueIDBytes
  )

-- | The kinds of ZeroMQ socket, used at the type level.
data Pattern
  = Router  | Dealer -- ^ Router Dealer
  | Pub     | Sub    -- ^ Pub Sub
  | Push    | Pull   -- ^ Push Pull

{- | What a published message is about. A subscription matches every topic that
starts with it, byte for byte: @"deck"@ also gets @"deck/keys"@ and
@"decks"@, and the empty topic gets everything.
-}
type Topic = ByteString

-- | Socket kind in, message shape out.
type family Envelope (p :: Pattern) (a :: Type) :: Type where
  Envelope 'Router a = (UniqueID, a)
  Envelope 'Dealer a = a
  Envelope 'Pub a = (Topic, a)
  Envelope 'Sub a = (Topic, a)
  Envelope 'Push a = a
  Envelope 'Pull a = a

-- | Which sockets may be joined.
type family CanLink (p :: Pattern) (q :: Pattern) :: Constraint where
  CanLink 'Router 'Dealer = ()
  CanLink 'Pub 'Sub = ()
  CanLink 'Push 'Pull = ()
  CanLink p q = TypeError ('Text "Can't link these sockets")

-- | Socket kind in, zeromq4-haskell's own socket type out.
type family Raw (p :: Pattern) :: Type where
  Raw 'Router = Z.Router
  Raw 'Dealer = Z.Dealer
  Raw 'Pub = Z.Pub
  Raw 'Sub = Z.Sub
  Raw 'Push = Z.Push
  Raw 'Pull = Z.Pull

{- | A real ZeroMQ socket, tagged with its pattern. The constructor is not
exported, so the tag always matches the socket inside.
-}
newtype Socket (p :: Pattern) = Socket (Z.Socket (Raw p))

-- | Patterns that can send, and how their envelope becomes frames.
class (Z.Sender (Raw p)) => CanSend (p :: Pattern) where
  wrap :: Socket p -> Envelope p Message -> NonEmpty ByteString

-- | Patterns that can receive, and how frames become their envelope.
class (Z.Receiver (Raw p)) => CanReceive (p :: Pattern) where
  unwrap :: Socket p -> [ByteString] -> Either String (Envelope p Message)

instance CanSend 'Router where
  wrap _ (uid, msg) = uniqueIDBytes uid <| toFrames msg

instance CanReceive 'Router where
  unwrap _ (ident : frames) = (,) <$> mkUniqueID ident <*> fromFrames frames
  unwrap _ [] = Left "empty message"

instance CanSend 'Dealer where
  wrap _ = toFrames

instance CanReceive 'Dealer where
  unwrap _ = fromFrames

instance CanSend 'Pub where
  wrap _ (topic, msg) = topic <| toFrames msg

instance CanReceive 'Sub where
  unwrap _ (topic : frames) = (,) topic <$> fromFrames frames
  unwrap _ [] = Left "empty message"

instance CanSend 'Push where
  wrap _ = toFrames

instance CanReceive 'Pull where
  unwrap _ = fromFrames

-- | Send whatever this kind of socket needs.
send :: (CanSend p) => Socket p -> Envelope p Message -> IO ()
send sock@(Socket raw) envelope = Z.sendMulti raw (wrap sock envelope)

-- | Receive whatever this kind of socket delivers.
receive :: (CanReceive p) => Socket p -> IO (Either String (Envelope p Message))
receive sock@(Socket raw) = unwrap sock <$> Z.receiveMulti raw

-- | Wait up to this many milliseconds; 'True' if there is a message to read.
waitReadable :: Socket p -> Int -> IO Bool
waitReadable (Socket raw) ms =
  any (not . null) <$> Z.poll (fromIntegral ms) [Z.Sock raw [Z.In] Nothing]

{- | Closing a socket waits this many milliseconds, at most, for messages that
have not left yet. ZeroMQ would otherwise wait forever for a peer that is not
there, or no longer reads.
-}
lingerMs :: Int
lingerMs = 1000

-- | Run an action with a router bound to an endpoint.
withRouter :: Endpoint -> (Socket 'Router -> IO a) -> IO a
withRouter endpoint action =
  Z.withContext $ \ctx ->
    Z.withSocket ctx Z.Router $ \raw -> do
      Z.setLinger (Z.restrict lingerMs) raw
      Z.bind raw endpoint
      action (Socket raw)

-- | Run an action with a dealer connected to an endpoint.
withDealer :: Endpoint -> UniqueID -> (Socket 'Dealer -> IO a) -> IO a
withDealer endpoint uid action =
  Z.withContext $ \ctx ->
    Z.withSocket ctx Z.Dealer $ \raw -> do
      Z.setLinger (Z.restrict lingerMs) raw
      Z.setIdentity (Z.restrict (uniqueIDBytes uid)) raw
      Z.connect raw endpoint
      action (Socket raw)

{- | Run an action with a publisher bound to an endpoint.

Sending never waits. A message goes to whoever is subscribed at that moment,
and is dropped for a subscriber that is not connected yet or is too far behind.
-}
withPub :: Endpoint -> (Socket 'Pub -> IO a) -> IO a
withPub endpoint action =
  Z.withContext $ \ctx ->
    Z.withSocket ctx Z.Pub $ \raw -> do
      Z.setLinger (Z.restrict lingerMs) raw
      Z.bind raw endpoint
      action (Socket raw)

{- | Run an action with a subscriber connected to an endpoint, subscribed to
these topics. With no topics it receives nothing until 'subscribe' is called;
use @[""]@ for everything.
-}
withSub :: Endpoint -> [Topic] -> (Socket 'Sub -> IO a) -> IO a
withSub endpoint topics action =
  Z.withContext $ \ctx ->
    Z.withSocket ctx Z.Sub $ \raw -> do
      Z.setLinger (Z.restrict lingerMs) raw
      mapM_ (Z.subscribe raw) topics
      Z.connect raw endpoint
      action (Socket raw)

-- | Also receive this topic. It takes a moment to reach the publisher.
subscribe :: Socket 'Sub -> Topic -> IO ()
subscribe (Socket raw) = Z.subscribe raw

{- | Undo one 'subscribe' to exactly this topic. Messages that are already on
their way may still arrive.
-}
unsubscribe :: Socket 'Sub -> Topic -> IO ()
unsubscribe (Socket raw) = Z.unsubscribe raw

{- | Which side of a push/pull link a socket is. The side there is one of
binds, and the side there are many of connects: a source of work binds its
push, and a collector of results binds its pull.
-}
data Attach
  = Bind Endpoint
  | Connect Endpoint
  deriving (Show, Eq)

attach :: Z.Socket t -> Attach -> IO ()
attach raw (Bind endpoint) = Z.bind raw endpoint
attach raw (Connect endpoint) = Z.connect raw endpoint

{- | Run an action with a push socket.

Each message goes to one puller, the pullers taking turns. Sending waits while
there is no puller, or while all of them have full queues.
-}
withPush :: Attach -> (Socket 'Push -> IO a) -> IO a
withPush side action =
  Z.withContext $ \ctx ->
    Z.withSocket ctx Z.Push $ \raw -> do
      Z.setLinger (Z.restrict lingerMs) raw
      attach raw side
      action (Socket raw)

-- | Run an action with a pull socket, fed by every pusher it is linked to.
withPull :: Attach -> (Socket 'Pull -> IO a) -> IO a
withPull side action =
  Z.withContext $ \ctx ->
    Z.withSocket ctx Z.Pull $ \raw -> do
      Z.setLinger (Z.restrict lingerMs) raw
      attach raw side
      action (Socket raw)
