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
import Object (ObjRef (ObjRef))
import qualified Object as Obj
import qualified Value

-- if the arrays are over this loadFactor ( count/capacity) we grow the table
maxLoadFactor :: Float
maxLoadFactor = 0.75

-- A hashtable doesnt own its entries
data HashTable = HashTable
  { capacityRef :: {-# UNPACK #-} !(IORef Int),
    countRef :: {-# UNPACK #-} !(IORef Int),
    keys :: MV.IOVector Obj.StringRef,
    values :: MV.IOVector Value.Value
  }

nullKey :: Obj.StringRef
nullKey = Obj.nullStringRef

nullValue = Value.NilV

tombstoneKey = nullKey

tombstoneValue = Value.BoolV False

type Entry = (Obj.StringRef, Value.Value)

entryKey (key, _) = key

entryValue (_, value) = value

isTombstoneEntry :: Entry -> Bool
isTombstoneEntry (key, value) = key == tombstoneKey && value == tombstoneValue

isEmptyEntry :: Entry -> Bool
isEmptyEntry (key, value) = key == nullKey && value == nullValue

{-# INLINE loadFactor #-}
loadFactor :: HashTable -> IO Float
loadFactor (HashTable {capacityRef, countRef}) = do
  cap <- readIORef capacityRef
  count <- readIORef countRef
  pure (fromIntegral count / fromIntegral cap)

initTable :: Int -> IO HashTable
initTable initCapacity = do
  keys <- MV.new initCapacity
  values <- MV.new initCapacity
  count <- newIORef 0
  cap <- newIORef initCapacity

  let table = HashTable {capacityRef = cap, countRef = count, keys = keys, values = values}
  -- init entries to null
  resetTable table

  pure table

writeEntry :: Int -> Obj.StringRef -> Value.Value -> HashTable -> IO ()
writeEntry idx key value table@(HashTable {countRef, keys, values}) = do
  MV.write keys idx key
  MV.write values idx value

  if key == nullKey
    then pure ()
    else do
      count <- readIORef countRef
      writeIORef countRef (count + 1)
      pure ()

tableSet :: Obj.StringRef -> Value.Value -> HashTable -> IO ()
tableSet key value table@(HashTable {countRef, keys, values}) = do
  loadF <- loadFactor table
  when (loadF >= maxLoadFactor) $ do
    growTable table

  (idx, entry) <- findEntry key table
  let isNewEntry = isEmptyEntry entry

  when isNewEntry $ do
    -- only update the count when the cell is empty
    modifyIORef' countRef (+ 1)

  writeEntryAtIdx idx (key, value) table

tableGet :: Obj.StringRef -> HashTable -> IO (Maybe Entry)
tableGet key table = do
  count <- readIORef (countRef table)
  if count == 0
    then pure Nothing
    else do
      (_, entry@(key, _)) <- findEntry key table
      if key == nullKey
        then pure Nothing
        else pure (Just entry)

tableDelete :: Obj.StringRef -> HashTable -> IO Bool
tableDelete key table = do
  (idx, entry) <- findEntry key table

  if entryKey entry == key
    then do
      writeEntryAtIdx idx (tombstoneKey, tombstoneValue) table
      pure True
    else pure False -- entry not present nothing to do

growTable :: HashTable -> IO ()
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

resetTable :: HashTable -> IO ()
resetTable table@(HashTable {keys, values, countRef}) = do
  -- reset to null entries
  MV.set keys nullKey
  MV.set values Value.NilV
  writeIORef countRef 0

copyTable :: HashTable -> IO HashTable
copyTable source@(HashTable {capacityRef, keys, values, countRef}) = do
  cap <- readIORef capacityRef
  count <- readIORef countRef
  copiedCap <- newIORef cap
  copiedCount <- newIORef count
  copiedKeys <- MV.new cap
  copiedValues <- MV.new cap
  MV.copy keys copiedKeys
  MV.copy values copiedValues

  pure HashTable {capacityRef = copiedCap, countRef = copiedCount, keys = copiedKeys, values = copiedValues}

{-# INLINE getEntry #-}
getEntry :: Int -> HashTable -> IO Entry
getEntry idx table@(HashTable {keys, values}) = do
  k <- MV.read keys idx
  v <- MV.read values idx
  pure (k, v)

{-# INLINE writeEntryAtIdx #-}
writeEntryAtIdx :: Int -> Entry -> HashTable -> IO ()
writeEntryAtIdx idx (key, value) table@(HashTable {keys, values}) = do
  MV.write keys idx key
  MV.write values idx value

findEntry :: Obj.StringRef -> HashTable -> IO (Int, Entry)
findEntry key table@(HashTable {keys, values, countRef, capacityRef}) = do
  capacity <- readIORef capacityRef
  loadF <- loadFactor table

  when (loadF > maxLoadFactor) $ do
    error "HashTable overflow" -- this should never happen and indicates a bug with the implementation
  let index = Obj.peekHash key `mod` capacity

  probe capacity table index Nothing
  where
    nextIdx !idx !cap = (idx + 1) `mod` cap

    probe :: Int -> HashTable -> Int -> Maybe (Int, Entry) -> IO (Int, Entry)
    probe !cap !table !idx !tombstone = do
      !entry <- getEntry idx table

      case entry of
        _ -- if current entry is the first tombstone to be found we store the tombstone and probe forward
          | isTombstoneEntry entry && isNothing tombstone ->
              probe cap table (nextIdx idx cap) (Just (idx, entry))
        -- if we reached and empty entry we check if we had prev found a tombstone then we return it else the entry
        -- this helps reuse the tombstone for inserts without breaking the probe chain
        _ | isEmptyEntry entry -> case tombstone of
          Just t -> pure t
          _ -> pure (idx, entry)
        -- if we found the key we return the entry
        _ | entryKey entry == key -> pure (idx, entry)
        -- otherwise we have a collision with filled entry and we probe forward
        _ -> probe cap table (nextIdx idx cap) tombstone
