-- | Components shared by the test modules.
module Support (Position (..), Velocity (..), Marker (..), Logged (..)) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.IORef (IORef, modifyIORef')
import Data.Maybe (isJust)
import Tenpo.ECS (Access, Component (componentOnChange, componentOnInsert, componentOnRemove))
import Tenpo.ECS qualified as ECS

newtype Position = Position Int deriving (Eq, Show)

newtype Velocity = Velocity Int deriving (Eq, Show)

data Marker = Marker deriving (Eq, Show)

-- | Logs its hooks, and whether it is in the world while a hook runs.
data Logged = Logged (IORef [String]) Int

instance (MonadIO m) => Component m Position

instance (MonadIO m) => Component m Velocity

instance (MonadIO m) => Component m Marker

instance Component IO Logged where
  componentOnInsert e (Logged ref v) = do
    present <- isJust <$> (ECS.lookup e :: Access IO (Maybe Logged))
    liftIO (modifyIORef' ref (("insert " ++ show v ++ " present=" ++ show present) :))
  componentOnChange e (Logged ref old) (Logged _ new) = do
    present <- isJust <$> (ECS.lookup e :: Access IO (Maybe Logged))
    liftIO (modifyIORef' ref (("change " ++ show old ++ " " ++ show new ++ " present=" ++ show present) :))
  componentOnRemove e (Logged ref v) = do
    present <- isJust <$> (ECS.lookup e :: Access IO (Maybe Logged))
    liftIO (modifyIORef' ref (("remove " ++ show v ++ " present=" ++ show present) :))
