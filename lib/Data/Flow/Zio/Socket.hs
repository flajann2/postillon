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
