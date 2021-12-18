{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module FRP
  -- Defining
  ( FRP
  , Entity
  , Stream
  , ReadEntity
  , WriteEntity
  , WriteStream
  , ReadStream
  , entity
  , stream
  , entityWrite'
  , entityRead'
  , streamRead'
  , streamWrite'
  -- Running
  , RunFRP
  , runFRP
  , writeEntity
  , readEntity
  , subscribeStream
  , writeStream
  ) where

import           Control.Concurrent
import           Control.Concurrent.MVar
import           Control.Monad.Identity
import           Control.Monad.Writer
import           Data.Foldable              (for_)
import           Data.Functor.Contravariant
import           Data.Functor.Invariant
import           Data.IORef
import           Data.Void
import           Prelude                    hiding (null)
import Quartet
import Control.Monad.State (StateT (StateT, runStateT), runState)
import Data.Map hiding (null, empty)
import Data.Dynamic (Dynamic, toDyn, fromDyn, Typeable)
import Actegory

type FRP f a = Static RunFRP f a

type RunFRP = StateT FRPState IO

data FRPState = FRPState
  { topics :: Map String Dynamic
  , refs :: Map String Dynamic
  }

-- | Entity instantiates CollapseP2P, ExpandS2P
-- i.e. nothing :: Entity ()
-- i.e. |&| :: Entity a -> Entity b -> Entity (a, b)
-- i.e. expand :: Entity (Either a b) -> (Entity a, Entity b)
-- Entity does not instantiate Functor nor Contravariant it's Invariant.
data Entity a = Entity
  { entityWrite :: WriteEntity a
  , entityRead  :: ReadEntity a
  }

instance ExpandS2P Entity where
  expand r = (Entity
    { entityWrite = fst . expand $ entityWrite r
    , entityRead = fst . expand $ entityRead r
    }, Entity
    { entityWrite = snd . expand $ entityWrite r
    , entityRead = snd . expand $ entityRead r
    })

instance MonoidalCategory Entity (,) () where
  none = Entity
    { entityWrite = none
    , entityRead = none
    }
  ea |.| eb = Entity
    { entityWrite = entityWrite ea |.| entityWrite eb
    , entityRead = entityRead ea |.| entityRead eb
    }

instance Actegory Entity (,) () Stream where
  entity |>| stream = Stream
    { streamWrite = entityWrite entity |>| streamWrite stream
    , streamRead = entityRead entity |>| streamRead stream
    }


instance Invariant Entity where
  invmap f g entity = Entity
    { entityWrite = invmap f g $ entityWrite entity
    , entityRead = invmap f g $ entityRead entity
    }

-- | Stream instatiates CollapseP2S, ExpandS2P
-- i.e. never :: Stream Void
-- i.e. ||| :: Stream a -> Stream b -> Stream (Either a b)
-- i.e. expand :: Stream (Either a b) -> (Stream a, Stream b)
-- Stream does not instantiate Functor nor Contravariant, it's Invariant
data Stream a = Stream
  { streamWrite :: WriteStream a
  , streamRead :: ReadStream a
  }

instance ExpandS2P Stream where
  expand t = (Stream
    { streamWrite = fst . expand $ streamWrite t
    , streamRead = fst . expand $ streamRead t
    }, Stream
    { streamWrite = snd . expand $ streamWrite t
    , streamRead = snd . expand $ streamRead t
    })

instance MonoidalCategory Stream Either Void where
  none = Stream
    { streamWrite = none
    , streamRead = none
    }
  ea |.| eb = Stream
    { streamWrite = streamWrite ea |.| streamWrite eb
    , streamRead = streamRead ea |.| streamRead eb
    }

instance Invariant Stream where
  invmap f g stream = Stream
    { streamWrite = invmap f g $ streamWrite stream
    , streamRead = invmap f g $ streamRead stream
    }

-- | WriteEntity instantiates CollapseP2P, ExpandS2P and Contravariant
newtype WriteEntity a = WriteEntity { runWriteEntity :: Maybe a -> IO () }

instance MonoidalCategory WriteEntity (,) () where
  none = WriteEntity $ \_ -> return ()
  isa |.| isb = WriteEntity $ \mab -> do
    runWriteEntity isa (fst <$> mab)
    runWriteEntity isb (snd <$> mab)

instance Actegory WriteEntity (,) () WriteStream where
  writeEntity |>| writeStream = WriteStream $ \(a, b) -> do
      runWriteEntity writeEntity (Just a)
      runWriteStream writeStream b

instance ExpandS2P WriteEntity where
  expand w = (WriteEntity $ runWriteEntity w . fmap Left, WriteEntity $ runWriteEntity w . fmap Right)

instance Invariant WriteEntity where
  invmap _ = contramap

instance Contravariant WriteEntity where
  contramap f is = WriteEntity $ runWriteEntity is . fmap f

-- | WriteStream instantiates CollapseP2S, ExpandS2P and Contravariant
newtype WriteStream a = WriteStream { runWriteStream :: a -> IO () }

instance MonoidalCategory WriteStream Either Void where
  none = WriteStream $ \_ -> return ()
  isa |.| isb = WriteStream $ either (runWriteStream isa) (runWriteStream isb)


instance ExpandS2P WriteStream where
  expand w = (WriteStream $ runWriteStream w . Left, WriteStream $ runWriteStream w . Right)

instance Invariant WriteStream where
  invmap _ = contramap

instance Contravariant WriteStream where
  contramap f is = WriteStream $ runWriteStream is . f

-- | ReadEntity instantiates CollapseP2P, ExpandS2P and Functor
newtype ReadEntity a = ReadEntity { runReadEntity :: IO (Maybe a) }

instance MonoidalCategory ReadEntity (,) () where
  none = ReadEntity $ return (Just ())
  rea |.| reb = ReadEntity $ (\ma mb -> (,) <$> ma <*> mb) <$> runReadEntity rea <*> runReadEntity reb

instance Actegory ReadEntity (,) () ReadStream where
  readEntity |>| readStream = ReadStream $ \ab2io -> do
        runReadStream readStream (\b -> do
          ma <- runReadEntity readEntity
          case ma of
            Nothing -> pure ()
            Just a -> ab2io (a, b)
          )

instance ExpandS2P ReadEntity where
  expand re = (ReadEntity $ maybe Nothing (either Just (const Nothing)) <$> runReadEntity re, ReadEntity $ maybe Nothing (either (const Nothing) Just) <$> runReadEntity re)

instance Invariant ReadEntity where
  invmap f _ readEntity = fmap f readEntity

instance Functor ReadEntity where
  fmap f oe = ReadEntity $ fmap f <$> runReadEntity oe

instance Applicative ReadEntity where
  pure = constant
  entity <*> rea = (\(f, a) -> f a) <$> (entity |.| rea)

-- | ReadStream instantiates CollapseP2S, ExpandS2P and Functor
newtype ReadStream a = ReadStream { runReadStream :: (a -> IO ()) -> IO () }

instance MonoidalCategory ReadStream Either Void where
  none = ReadStream $ \_ -> return ()
  osa |.| osb = ReadStream $ \aorb2io -> do
    runReadStream osa $ aorb2io . Left
    runReadStream osb $ aorb2io . Right


instance ExpandS2P ReadStream where
  expand ss = (ReadStream $ \a2io -> runReadStream ss $ \aorb -> either a2io (const (return ())) aorb, ReadStream $ \b2io -> runReadStream ss $ \aorb -> either (const (return ())) b2io aorb)

instance Functor ReadStream where
  fmap f os = ReadStream $ \b2io -> runReadStream os (b2io . f)

instance Invariant ReadStream where
  invmap f _ subscribeStream = fmap f subscribeStream

-- Defining

entity :: Typeable a => String -> FRP Entity a
entity name = Static $ StateT $ \state -> case Data.Map.lookup name (refs state) of
  Nothing -> do
    ioref <- newIORef Nothing
    let entity = Entity
          { entityWrite = WriteEntity $ writeIORef ioref
          , entityRead = ReadEntity $ readIORef ioref
          }
    return (entity, state { refs = insert name (toDyn entity) (refs state) })
  Just d -> return (fromDyn d undefined, state)

stream :: Typeable a => String -> FRP Stream a
stream name = Static $ StateT $ \state -> case Data.Map.lookup name (topics state) of
  Nothing -> do
    mvarsRef <- newIORef []
    let stream = Stream
          { streamWrite = WriteStream $ \a -> do
              mvars <- readIORef mvarsRef
              for_ mvars $ \mvar -> putMVar mvar a
          , streamRead = ReadStream $ \action -> do
              mvar <- newEmptyMVar
              modifyIORef mvarsRef (mvar:)
              void $ forkIO $ forever $ takeMVar mvar >>= action
          }
    return (stream, state { topics = insert name (toDyn stream) (topics state)})
  Just d -> return (fromDyn d undefined, state)

entityWrite' :: FRP Entity a -> FRP WriteEntity a
entityWrite' r = Static $ entityWrite <$> runStatic r

entityRead' :: FRP Entity a -> FRP ReadEntity a
entityRead' r = Static $ entityRead <$> runStatic r

streamRead' :: FRP Stream a -> FRP ReadStream a
streamRead' t = Static $ streamRead <$> runStatic t

streamWrite' :: FRP Stream a -> FRP WriteStream a
streamWrite' t = Static $ streamWrite <$> runStatic t

connect :: ReadStream a -> WriteEntity a -> IO ()
connect subscribeStream writeEntity = runReadStream subscribeStream (runWriteEntity writeEntity . Just)

-- last but not least, things for free (these functions are not exported, it's just for documentation)

_nothingRef :: FRP Entity ()
_nothingRef = none

_nothingReadEntity :: FRP ReadEntity ()
_nothingReadEntity = none

_nothingWriteEntity :: FRP WriteEntity ()
_nothingWriteEntity = none

_constantReadEntity :: a -> FRP ReadEntity a
_constantReadEntity = constant

_nullWriteEntity :: FRP WriteEntity a
_nullWriteEntity = null ()

_neverTopic :: FRP Stream Void
_neverTopic = none

_neverWriteStream :: FRP WriteStream Void
_neverWriteStream = none

_emptySubscribeStream :: FRP ReadStream a
_emptySubscribeStream = empty

-- Running

runFRP :: RunFRP a -> IO a
runFRP statet = do
  (a, _) <- runStateT statet emptyFRPState
  return a
  where
    emptyFRPState :: FRPState
    emptyFRPState = FRPState
      { topics = mempty
      , refs = mempty}

writeEntity :: FRP WriteEntity a -> Maybe a -> RunFRP ()
writeEntity writeEntity ma = do
  we <- runStatic writeEntity
  liftIO $ runWriteEntity we ma

readEntity :: FRP ReadEntity a -> RunFRP (Maybe a)
readEntity readEntity = do
  re <- runStatic readEntity
  liftIO $ runReadEntity re

subscribeStream :: FRP ReadStream a -> (a -> IO ()) -> RunFRP ()
subscribeStream subscribeStream action = do
  ss <- runStatic subscribeStream
  liftIO $ runReadStream ss action

writeStream :: FRP WriteStream a -> a -> RunFRP ()
writeStream writeStream a = do
  ws <- runStatic writeStream
  liftIO $ runWriteStream ws a

--

enrichSubscribeStream :: ReadEntity a -> ReadStream b -> ReadStream (a, b)
enrichSubscribeStream = (|>|)

enrichWriteStream :: WriteEntity a -> WriteStream b -> WriteStream (a, b)
enrichWriteStream = (|>|)

enrichTopicStream :: Entity a -> Stream b -> Stream (a, b)
enrichTopicStream = (|>|)
