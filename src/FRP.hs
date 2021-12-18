{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}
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
  , ref
  , topic
  , writeRef'
  , readRef'
  , readTopic'
  , writeTopic'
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
  { writeRef :: WriteEntity a
  , readRef  :: ReadEntity a
  }

instance ExpandS2P Entity where
  expand r = (Entity
    { writeRef = fst . expand $ writeRef r
    , readRef = fst . expand $ readRef r
    }, Entity
    { writeRef = snd . expand $ writeRef r
    , readRef = snd . expand $ readRef r
    })

instance MonoidalCategory Entity (,) () where
  none = Entity
    { writeRef = none
    , readRef = none
    }
  ea |.| eb = Entity
    { writeRef = writeRef ea |.| writeRef eb
    , readRef = readRef ea |.| readRef eb
    }

instance Actegory Entity (,) () Stream where
  ref |>| topic = Stream
    { writeTopic = WriteStream $ \(a, b) -> do
      runWriteEntity (writeRef ref) (Just a)
      runWriteStream (writeTopic topic) b
    , readTopic = ReadStream $ \ab2io -> do
        runReadStream (readTopic topic) (\b -> do
          ma <- runReadEntity (readRef ref)
          case ma of
            Nothing -> pure ()
            Just a -> ab2io (a, b)
          )
    }


instance Invariant Entity where
  invmap f g ref = Entity
    { writeRef = invmap f g $ writeRef ref
    , readRef = invmap f g $ readRef ref
    }

-- | Stream instatiates CollapseP2S, ExpandS2P
-- i.e. never :: Stream Void
-- i.e. ||| :: Stream a -> Stream b -> Stream (Either a b)
-- i.e. expand :: Stream (Either a b) -> (Stream a, Stream b)
-- Stream does not instantiate Functor nor Contravariant, it's Invariant
data Stream a = Stream
  { writeTopic     :: WriteStream a
  , readTopic :: ReadStream a
  }

instance ExpandS2P Stream where
  expand t = (Stream
    { writeTopic = fst . expand $ writeTopic t
    , readTopic = fst . expand $ readTopic t
    }, Stream
    { writeTopic = snd . expand $ writeTopic t
    , readTopic = snd . expand $ readTopic t
    })

instance MonoidalCategory Stream Either Void where
  none = Stream
    { writeTopic = none
    , readTopic = none
    }
  ea |.| eb = Stream
    { writeTopic = writeTopic ea |.| writeTopic eb
    , readTopic = readTopic ea |.| readTopic eb
    }

instance Actegory Stream Either Void Entity where
  topic |>| ref = Entity
    { writeRef = WriteEntity $ \maorb -> do
        case maorb of
          Nothing -> return ()
          Just (Left a) -> do
            runWriteStream (writeTopic topic) a
          Just (Right b) -> do
            runWriteEntity (writeRef ref) (Just b)
    , readRef = ReadEntity $ do
      undefined
    }

instance Invariant Stream where
  invmap f g topic = Stream
    { writeTopic = invmap f g $ writeTopic topic
    , readTopic = invmap f g $ readTopic topic
    }

-- | WriteEntity instantiates CollapseP2P, ExpandS2P and Contravariant
newtype WriteEntity a = WriteEntity { runWriteEntity :: Maybe a -> IO () }

instance MonoidalCategory WriteEntity (,) () where
  none = WriteEntity $ \_ -> return ()
  isa |.| isb = WriteEntity $ \mab -> do
    runWriteEntity isa (fst <$> mab)
    runWriteEntity isb (snd <$> mab)

instance Actegory WriteEntity (,) () WriteStream where
  (|>|) = undefined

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


instance Actegory WriteStream Either Void WriteEntity where
  (|>|) = undefined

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
  (|>|) = undefined

instance ExpandS2P ReadEntity where
  expand re = (ReadEntity $ maybe Nothing (either Just (const Nothing)) <$> runReadEntity re, ReadEntity $ maybe Nothing (either (const Nothing) Just) <$> runReadEntity re)

instance Invariant ReadEntity where
  invmap f _ readEntity = fmap f readEntity

instance Functor ReadEntity where
  fmap f oe = ReadEntity $ fmap f <$> runReadEntity oe

instance Applicative ReadEntity where
  pure = constant
  ref <*> rea = (\(f, a) -> f a) <$> (ref |.| rea)

-- | ReadStream instantiates CollapseP2S, ExpandS2P and Functor
newtype ReadStream a = ReadStream { runReadStream :: (a -> IO ()) -> IO () }

instance MonoidalCategory ReadStream Either Void where
  none = ReadStream $ \_ -> return ()
  osa |.| osb = ReadStream $ \aorb2io -> do
    runReadStream osa $ aorb2io . Left
    runReadStream osb $ aorb2io . Right

instance Actegory ReadStream Either Void ReadEntity where
  readStream |>| readEntity = undefined

instance ExpandS2P ReadStream where
  expand ss = (ReadStream $ \a2io -> runReadStream ss $ \aorb -> either a2io (const (return ())) aorb, ReadStream $ \b2io -> runReadStream ss $ \aorb -> either (const (return ())) b2io aorb)

instance Functor ReadStream where
  fmap f os = ReadStream $ \b2io -> runReadStream os (b2io . f)

instance Invariant ReadStream where
  invmap f _ subscribeStream = fmap f subscribeStream

-- Defining

ref :: Typeable a => String -> FRP Entity a
ref name = Static $ StateT $ \state -> case Data.Map.lookup name (refs state) of
  Nothing -> do
    ioref <- newIORef Nothing
    let ref = Entity
          { writeRef = WriteEntity $ writeIORef ioref
          , readRef = ReadEntity $ readIORef ioref
          }
    return (ref, state { refs = insert name (toDyn ref) (refs state) })
  Just d -> return (fromDyn d undefined, state)

topic :: Typeable a => String -> FRP Stream a
topic name = Static $ StateT $ \state -> case Data.Map.lookup name (topics state) of
  Nothing -> do
    mvarsRef <- newIORef []
    let topic = Stream
          { writeTopic = WriteStream $ \a -> do
              mvars <- readIORef mvarsRef
              for_ mvars $ \mvar -> putMVar mvar a
          , readTopic = ReadStream $ \action -> do
              mvar <- newEmptyMVar
              modifyIORef mvarsRef (mvar:)
              void $ forkIO $ forever $ takeMVar mvar >>= action
          }
    return (topic, state { topics = insert name (toDyn topic) (topics state)})
  Just d -> return (fromDyn d undefined, state)

writeRef' :: FRP Entity a -> FRP WriteEntity a
writeRef' r = Static $ writeRef <$> runStatic r

readRef' :: FRP Entity a -> FRP ReadEntity a
readRef' r = Static $ readRef <$> runStatic r

readTopic' :: FRP Stream a -> FRP ReadStream a
readTopic' t = Static $ readTopic <$> runStatic t

writeTopic' :: FRP Stream a -> FRP WriteStream a
writeTopic' t = Static $ writeTopic <$> runStatic t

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
