{-# LANGUAGE ConstraintKinds #-}

module HashTable where

import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import qualified Data.Vector.Storable.Mutable as MV
import Foreign (Storable (peekByteOff, pokeByteOff), Word32, nullPtr)
import Foreign.C (CChar (CChar), CString)
import GHC.Float (divideFloat)
import GHC.Generics (Rec0)
import GHC.IO (unsafePerformIO)
import GHC.IO.Device (SeekMode (AbsoluteSeek))
import Type.Reflection (SomeTypeRep)

-- if the arrays are over this loadFactor ( count/capacity) we grow the table
maxLoadFactor :: Float
maxLoadFactor = 0.75

type KeyEq k = (k -> k -> Bool)

type HashFn k = (k -> IO Int)

-- A hashtable doesnt own its entries
data HashTable k v = HashTable
  { capacityRef :: {-# UNPACK #-} !(IORef Int),
    countRef :: {-# UNPACK #-} !(IORef Int),
    keys :: MV.IOVector k,
    values :: MV.IOVector v,
    emptyKey :: !k,
    emptyValue :: !v,
    tombstoneValue :: !v
  }

class Hash k where
  hash :: HashFn k

type Key k = (Eq k, Hash k, Storable k)

type Value v = (Eq v, Storable v)

type Entry k v = (k, v)

entryKey (key, _) = key

entryValue (_, value) = value

isTombstoneEntry :: (Eq k, Eq v) => Entry k v -> HashTable k v -> Bool
isTombstoneEntry (key, value) table = key == emptyKey table && value == tombstoneValue table

isEmptyEntry :: (Eq k, Eq v) => Entry k v -> HashTable k v -> Bool
isEmptyEntry (key, value) table = key == emptyKey table && value == emptyValue table

-- if a entry is either empty or tombstoned
isNilEntry :: (Eq k, Eq v) => Entry k v -> HashTable k v -> Bool
isNilEntry (key, value) table = key == emptyKey table

{-# INLINE loadFactor #-}
loadFactor :: HashTable k v -> IO Float
loadFactor (HashTable {capacityRef, countRef}) = do
  cap <- readIORef capacityRef
  count <- readIORef countRef
  pure (fromIntegral count / fromIntegral cap)

initTable :: (Key k, Value v) => Int -> k -> v -> v -> IO (HashTable k v)
initTable initCapacity emptyKey emptyValue tombstoneValue = do
  keys <- MV.new initCapacity
  values <- MV.new initCapacity
  count <- newIORef 0
  cap <- newIORef initCapacity

  let table =
        HashTable
          { capacityRef = cap,
            countRef = count,
            keys = keys,
            values = values,
            emptyKey = emptyKey,
            emptyValue = emptyValue,
            tombstoneValue = tombstoneValue
          }
  -- init entries to null
  resetTable table

  pure table

tableSet :: (Key k, Value v) => k -> v -> HashTable k v -> IO ()
tableSet key value table@(HashTable {countRef, keys, values}) = do
  loadF <- loadFactor table
  when (loadF >= maxLoadFactor) $ do
    growTable table

  (idx, entry) <- findEntry key table
  let isNewEntry = isEmptyEntry entry table

  when isNewEntry $ do
    -- only update the count when the cell is empty
    modifyIORef' countRef (+ 1)

  writeEntryAtIdx idx (key, value) table

tableGet :: (Key k, Value v) => k -> HashTable k v -> IO (Maybe (Entry k v))
tableGet key table = do
  count <- readIORef (countRef table)
  if count == 0
    then pure Nothing
    else do
      (_, entry@(key, _)) <- findEntry key table
      if key == emptyKey table
        then pure Nothing
        else pure (Just entry)

tableDelete :: (Key k, Value v) => k -> HashTable k v -> IO Bool
tableDelete key table = do
  (idx, entry) <- findEntry key table

  if entryKey entry == key
    then do
      writeEntryAtIdx idx (emptyKey table, tombstoneValue table) table
      pure True
    else pure False -- entry not present nothing to do

growTable :: (Key k, Value v) => HashTable k v -> IO ()
growTable table = do
  oldCap <- readIORef (capacityRef table)
  let newCap = oldCap * 2

  -- copy table
  oldTable <- copyTable table
  -- adjust the vectors
  writeIORef (capacityRef table) newCap
  MV.grow (keys table) newCap
  MV.grow (values table) newCap
  -- reset to null entries
  resetTable table
  -- reinsert entries
  forM_
    [0 .. oldCap]
    $ \idx -> do
      k <- MV.read (keys oldTable) idx
      v <- MV.read (values oldTable) idx
      tableSet k v table

resetTable :: (Key k, Value v) => HashTable k v -> IO ()
resetTable table@(HashTable {keys, values, countRef}) = do
  -- reset to null entries
  MV.set keys (emptyKey table)
  MV.set values (emptyValue table)
  writeIORef countRef 0

copyTable :: (Key k, Value v) => HashTable k v -> IO (HashTable k v)
copyTable source@(HashTable {capacityRef, keys, values, countRef}) = do
  cap <- readIORef capacityRef
  count <- readIORef countRef
  copiedCap <- newIORef cap
  copiedCount <- newIORef count
  copiedKeys <- MV.new cap
  copiedValues <- MV.new cap
  MV.copy keys copiedKeys
  MV.copy values copiedValues

  pure source {capacityRef = copiedCap, countRef = copiedCount, keys = copiedKeys, values = copiedValues}

{-# INLINE getEntry #-}
getEntry :: (Storable k, Storable v) => Int -> HashTable k v -> IO (Entry k v)
getEntry idx table@(HashTable {keys, values}) = do
  k <- MV.read keys idx
  v <- MV.read values idx
  pure (k, v)

{-# INLINE writeEntryAtIdx #-}
writeEntryAtIdx :: (Key k, Value v) => Int -> Entry k v -> HashTable k v -> IO ()
writeEntryAtIdx idx (key, value) table@(HashTable {keys, values}) = do
  MV.write keys idx key
  MV.write values idx value

findEntry :: (Key k, Value v) => k -> HashTable k v -> IO (Int, Entry k v)
findEntry key table = do
  h <- hash key
  findEntry_ key (h) (\a b -> pure $ a == b) table

-- capacity <- readIORef capacityRef
-- loadF <- loadFactor table
--
-- when (loadF > maxLoadFactor) $ do
--   error "HashTable overflow" -- this should never happen and indicates a bug with the implementation
-- let index = hash key `mod` capacity
--
-- let keyEq = case customKeyEq of
--       Nothing -> (==)
--       Just f -> f
--
-- probe capacity table key index Nothing keyEq
-- where
--   nextIdx !idx !cap = (idx + 1) `mod` cap
--
--   probe :: (Key k, Value v) => Int -> HashTable k v -> k -> Int -> Maybe (Int, Entry k v) -> (k -> k -> Bool) -> IO (Int, Entry k v)
--   probe !cap !table !key !idx !tombstone keyEq = do
--     !entry <- getEntry idx table
--
--     case entry of
--       _ -- if current entry is the first tombstone to be found we store the tombstone and probe forward
--         | isTombstoneEntry entry table && isNothing tombstone ->
--             probe cap table key (nextIdx idx cap) (Just (idx, entry)) keyEq
--       -- if we reached and empty entry we check if we had prev found a tombstone then we return it else the entry
--       -- this helps reuse the tombstone for inserts without breaking the probe chain
--       _ | isEmptyEntry entry table -> case tombstone of
--         Just t -> pure t
--         _ -> pure (idx, entry)
--       -- if we found the key we return the entry
--       _ | keyEq (entryKey entry) key -> pure (idx, entry)
--       -- otherwise we have a collision with filled entry and we probe forward
--       _ -> probe cap table key (nextIdx idx cap) tombstone keyEq

findEntry_ :: (Key k, Value v, Storable a, Eq a) => a -> Int -> (a -> k -> IO Bool) -> HashTable k v -> IO (Int, Entry k v)
findEntry_ needle hash keyEq table@(HashTable {keys, values, countRef, capacityRef}) = do
  capacity <- readIORef capacityRef
  loadF <- loadFactor table

  when (loadF > maxLoadFactor) $ do
    error "HashTable overflow" -- this should never happen and indicates a bug with the implementation
  let index = hash `mod` capacity

  let probe !cap !table !needle !idx !tombstone = do
        !entry <- getEntry idx table

        case entry of
          _ -- if current entry is the first tombstone to be found we store the tombstone and probe forward
            | isTombstoneEntry entry table && isNothing tombstone ->
                probe cap table needle (nextIdx idx cap) (Just (idx, entry))
          -- if we reached and empty entry we check if we had prev found a tombstone then we return it else the entry
          -- this helps reuse the tombstone for inserts without breaking the probe chain
          _ | isEmptyEntry entry table -> case tombstone of
            Just t -> pure t
            _ -> pure (idx, entry)
          _ -> do
            -- if we found the key we return the entry
            -- otherwise we have a collision with filled entry and we probe forward
            keyIsEqual <- keyEq needle $ entryKey entry
            if keyIsEqual
              then pure (idx, entry)
              else probe cap table needle (nextIdx idx cap) tombstone

  probe capacity table needle index Nothing
  where
    nextIdx !idx !cap = (idx + 1) `mod` cap
