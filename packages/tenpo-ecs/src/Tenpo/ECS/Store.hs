-- | A mutable sparse set: the components of one type, keyed by entity id.
--
-- The values live in a dense array, and a sparse array maps an entity id to
-- its place in the dense array. Reading, writing and removing take constant
-- time, and the values are not scattered over a tree, so a collection of the
-- garbage collector has less to copy.
--
-- The dense array is not kept in order, because removing swaps the last
-- element into the hole. 'storeEntities' gives the entity ids in ascending
-- order, and sorts the dense array first if it is out of order.
module Tenpo.ECS.Store
  ( Store,
    newStore,
    storeLookup,
    storeInsert,
    storeRemove,
    storeMember,
    storeSize,
    storeEntities,
  )
where

import Control.Monad (forM_, unless, when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Vector.Mutable qualified as MV
import Data.Vector.Unboxed.Mutable qualified as UMV

data Store a = Store
  { -- | Entity id to place in the dense arrays, or -1.
    storeSparse :: !(IORef (UMV.IOVector Int)),
    -- | Place to entity id.
    storeIds :: !(IORef (UMV.IOVector Int)),
    -- | Place to value.
    storeValues :: !(IORef (MV.IOVector a)),
    storeCount :: !(IORef Int),
    -- | Whether the entity ids in the dense array ascend.
    storeSorted :: !(IORef Bool)
  }

initialCapacity :: Int
initialCapacity = 16

-- | A store without entities.
newStore :: IO (Store a)
newStore =
  Store
    <$> (UMV.replicate initialCapacity (-1) >>= newIORef)
    <*> (UMV.new initialCapacity >>= newIORef)
    <*> (MV.new initialCapacity >>= newIORef)
    <*> newIORef 0
    <*> newIORef True

-- | The place of an entity in the dense arrays.
placeOf :: Store a -> Int -> IO Int
placeOf store e = do
  sparse <- readIORef (storeSparse store)
  if e < 0 || e >= UMV.length sparse
    then pure (-1)
    else UMV.unsafeRead sparse e

storeMember :: Store a -> Int -> IO Bool
storeMember store e = (>= 0) <$> placeOf store e

storeSize :: Store a -> IO Int
storeSize = readIORef . storeCount

storeLookup :: Store a -> Int -> IO (Maybe a)
storeLookup store e = do
  place <- placeOf store e
  if place < 0
    then pure Nothing
    else do
      values <- readIORef (storeValues store)
      Just <$> MV.unsafeRead values place

-- | Set the value of an entity. Gives the value that it replaces.
storeInsert :: Store a -> Int -> a -> IO (Maybe a)
storeInsert store e value = do
  place <- placeOf store e
  if place >= 0
    then do
      values <- readIORef (storeValues store)
      old <- MV.unsafeRead values place
      MV.unsafeWrite values place value
      pure (Just old)
    else do
      ensureSparse store e
      count <- readIORef (storeCount store)
      ensureDense store count
      ids <- readIORef (storeIds store)
      values <- readIORef (storeValues store)
      sparse <- readIORef (storeSparse store)
      when (count > 0) $ do
        lastId <- UMV.unsafeRead ids (count - 1)
        when (lastId > e) (writeIORef (storeSorted store) False)
      UMV.unsafeWrite ids count e
      MV.unsafeWrite values count value
      UMV.unsafeWrite sparse e count
      writeIORef (storeCount store) $! count + 1
      pure Nothing

-- | Remove an entity. Gives the value that it had.
storeRemove :: Store a -> Int -> IO (Maybe a)
storeRemove store e = do
  place <- placeOf store e
  if place < 0
    then pure Nothing
    else do
      count <- readIORef (storeCount store)
      ids <- readIORef (storeIds store)
      values <- readIORef (storeValues store)
      sparse <- readIORef (storeSparse store)
      old <- MV.unsafeRead values place
      let lastPlace = count - 1
      when (place /= lastPlace) $ do
        lastId <- UMV.unsafeRead ids lastPlace
        lastValue <- MV.unsafeRead values lastPlace
        UMV.unsafeWrite ids place lastId
        MV.unsafeWrite values place lastValue
        UMV.unsafeWrite sparse lastId place
        writeIORef (storeSorted store) False
      MV.unsafeWrite values lastPlace emptySlot
      UMV.unsafeWrite sparse e (-1)
      writeIORef (storeCount store) $! lastPlace
      pure (Just old)

-- | What a free place of the dense array holds, so that it does not keep a
-- removed value alive.
emptySlot :: a
emptySlot = error "Tenpo.ECS.Store: empty slot"

-- | The entity ids in ascending order.
storeEntities :: Store a -> IO [Int]
storeEntities store = do
  sorted <- readIORef (storeSorted store)
  unless sorted (sortStore store)
  count <- readIORef (storeCount store)
  ids <- readIORef (storeIds store)
  let go i acc
        | i < 0 = pure acc
        | otherwise = do
            e <- UMV.unsafeRead ids i
            go (i - 1) (e : acc)
  go (count - 1) []

-- | Put the dense arrays in the order of the entity ids.
sortStore :: Store a -> IO ()
sortStore store = do
  count <- readIORef (storeCount store)
  ids <- readIORef (storeIds store)
  values <- readIORef (storeValues store)
  sparse <- readIORef (storeSparse store)
  entries <- mapM (\i -> (,) <$> UMV.unsafeRead ids i <*> MV.unsafeRead values i) [0 .. count - 1]
  forM_ (zip [0 ..] (sortOn fst entries)) $ \(place, (e, value)) -> do
    UMV.unsafeWrite ids place e
    MV.unsafeWrite values place value
    UMV.unsafeWrite sparse e place
  writeIORef (storeSorted store) True

-- | Make room in the sparse array for the entity id.
ensureSparse :: Store a -> Int -> IO ()
ensureSparse store e = do
  sparse <- readIORef (storeSparse store)
  when (e >= UMV.length sparse) $ do
    let capacity = max (e + 1) (2 * UMV.length sparse)
    bigger <- UMV.replicate capacity (-1)
    UMV.copy (UMV.slice 0 (UMV.length sparse) bigger) sparse
    writeIORef (storeSparse store) bigger

-- | Make room in the dense arrays for one more element.
ensureDense :: Store a -> Int -> IO ()
ensureDense store count = do
  ids <- readIORef (storeIds store)
  when (count >= UMV.length ids) $ do
    values <- readIORef (storeValues store)
    let capacity = 2 * UMV.length ids
    biggerIds <- UMV.new capacity
    biggerValues <- MV.new capacity
    UMV.copy (UMV.slice 0 count biggerIds) (UMV.slice 0 count ids)
    MV.copy (MV.slice 0 count biggerValues) (MV.slice 0 count values)
    writeIORef (storeIds store) biggerIds
    writeIORef (storeValues store) biggerValues
