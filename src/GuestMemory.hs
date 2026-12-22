module GuestMemory
    ( Memory, empty, allocate, release, valid, load, store, bytes, putBytes
    , cString, strings, putString, putStrings, changeBreak
    ) where

import Data.Bits
import qualified Data.ByteString as B
import Data.Int (Int64)
import qualified Data.IntMap.Strict as M
import Data.List (foldl')

-- Blocks are sparse, indexed by aligned eight-byte words.
data Block = Block !Int64 !(M.IntMap Int64)
data Memory = Memory !Int64 !(M.IntMap Block)

heapBase, heapLimit :: Int64
heapBase = 0x40000000
heapLimit = 256 * 1024 * 1024

empty :: Memory
empty = Memory 0x100000000 (M.singleton (fromIntegral heapBase) (Block 0 M.empty))

allocate :: Int64 -> Memory -> (Int64, Memory)
allocate size = allocateWith size M.empty

allocateWith :: Int64 -> M.IntMap Int64 -> Memory -> (Int64, Memory)
allocateWith size cells (Memory next blocks) =
    (next, Memory (next + ((size + 15) .&. complement 7))
                  (M.insert (fromIntegral next) (Block size cells) blocks))

release :: Int64 -> Memory -> Memory
release addr (Memory next blocks) = Memory next (M.delete (fromIntegral addr) blocks)

region :: Memory -> Int64 -> Int64 -> Maybe (Int, Int, M.IntMap Int64)
region (Memory _ blocks) addr count = do
    (base, Block size cells) <- M.lookupLE (fromIntegral addr) blocks
    let offset = addr - fromIntegral base
    if count >= 0 && offset <= size - count
        then Just (base, fromIntegral offset, cells)
        else Nothing

valid :: Memory -> Int64 -> Int64 -> Bool
valid mem addr count = count == 0 || case region mem addr count of
    Nothing -> False
    Just _ -> True

readCell :: M.IntMap Int64 -> Int -> Int64
readCell cells offset = M.findWithDefault 0 (offset `div` 8) cells

byte :: M.IntMap Int64 -> Int -> Int64
byte cells i = (readCell cells i `shiftR` (8 * (i .&. 7))) .&. 255

setByte :: Int -> Int64 -> M.IntMap Int64 -> M.IntMap Int64
setByte i v cells =
    let shiftBits = 8 * (i .&. 7)
        cleared = readCell cells i .&. complement (255 `shiftL` shiftBits)
    in M.insert (i `div` 8) (cleared .|. ((v .&. 255) `shiftL` shiftBits)) cells

load :: Memory -> Int64 -> Int -> Maybe Int64
load mem addr width = do
    (_, offset, cells) <- region mem addr (fromIntegral width)
    return $ if width == 8 && offset `mod` 8 == 0 then readCell cells offset
        else foldr (\i n -> byte cells (offset + i) .|. (n `shiftL` 8)) 0 [0..width-1]

update :: Memory -> Int64 -> Int64 -> (Int -> M.IntMap Int64 -> M.IntMap Int64) -> Maybe Memory
update mem@(Memory next blocks) addr count f = do
    (base, offset, cells) <- region mem addr count
    return $ Memory next (M.adjust (\(Block n _) -> Block n (f offset cells)) base blocks)

store :: Memory -> Int64 -> Int -> Int64 -> Maybe Memory
store mem addr width value = update mem addr (fromIntegral width) $ \offset cells ->
    if width == 8 && offset `mod` 8 == 0 then M.insert (offset `div` 8) value cells
    else foldl' (\m i -> setByte (offset+i) (value `shiftR` (8*i)) m) cells [0..width-1]

bytes :: Memory -> Int64 -> Int64 -> Maybe B.ByteString
bytes _ _ 0 = Just B.empty
bytes mem addr count = do
    (_, offset, cells) <- region mem addr count
    return $ fst $ B.unfoldrN (fromIntegral count) (\i -> Just (fromIntegral (byte cells i), i+1)) offset

putBytes :: Memory -> Int64 -> B.ByteString -> Maybe Memory
putBytes mem _ bs | B.null bs = Just mem
putBytes mem addr bs = update mem addr (fromIntegral (B.length bs)) $ \offset cells ->
    foldl' (\m i -> setByte (offset+i) (fromIntegral (B.index bs i)) m) cells [0..B.length bs-1]

cString :: Memory -> Int64 -> Maybe B.ByteString
cString mem addr = do
    (_, start, cells) <- region mem addr 1
    let scan n | n >= 131072 = Nothing
               | byte cells (start+n) == 0 = do
                    _ <- region mem addr (fromIntegral n+1)
                    bytes mem addr (fromIntegral n)
               | otherwise = scan (n+1)
    scan 0

strings :: Memory -> Int64 -> Maybe [B.ByteString]
strings _ 0 = Just []
strings mem addr = go addr 16384
  where
    go :: Int64 -> Int -> Maybe [B.ByteString]
    go _ 0 = Nothing
    go p n = do
        ptr <- load mem p 8
        if ptr == 0 then Just [] else (:) <$> cString mem ptr <*> go (p+8) (n-1)

putString :: B.ByteString -> Memory -> (Int64, Memory)
putString bs = allocateWith (fromIntegral (B.length bs)+1) cells
  where
    cells = foldl' insert M.empty [0..B.length bs-1]
    insert m i = setByte i (fromIntegral (B.index bs i)) m

putStrings :: [B.ByteString] -> Memory -> (Int64, Memory)
putStrings strs mem =
    let (cells, next) = foldl' insert (M.empty, mem) (zip [0..] strs)
        insert (m, current) (index, str) =
            let (p, after) = putString str current
            in (M.insert index p m, after)
    in allocateWith (8 * (fromIntegral (length strs)+1)) cells next

changeBreak :: Int64 -> Memory -> (Int64, Memory)
changeBreak requested mem@(Memory next blocks) =
    let key = fromIntegral heapBase
        Block size cells = M.findWithDefault (Block 0 M.empty) key blocks
        n = requested - heapBase
        trimmed | n >= size = cells
                | otherwise = M.mapMaybeWithKey (trim n) cells
    in if requested < heapBase || n > heapLimit then (heapBase+size, mem)
       else (requested, Memory next (M.insert key (Block n trimmed) blocks))
  where
    trim n k v
        | remaining <= 0 = Nothing
        | remaining >= 8 = Just v
        | otherwise = Just (v .&. ((1 `shiftL` (8*remaining))-1))
      where remaining = fromIntegral n - k*8
