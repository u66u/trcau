{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE StrictData #-}

module TRCAU.Bitvec
  ( BitVec,
    emptyBV,
    fullBV,
    singletonBV,
    fromWordsBV,
    orBV,
    andBV,
    diffBV,
    nullBV,
    countBV,
    memberBV,
    toListBV,
    bitVecSize,
  )
where

import Control.Monad (when)
import Control.Monad.ST (runST)
import Data.Bits
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word64)

data BitVec = BitVec !Int !(U.Vector Word64)
  deriving (Eq, Ord)

instance Show BitVec where
  show bv = "{" ++ go (toListBV bv) ++ "}"
    where
      go [] = ""
      go [x] = show x
      go (x : xs) = show x ++ "," ++ go xs

bitVecSize :: BitVec -> Int
bitVecSize (BitVec n _) = n

wordCount :: Int -> Int
wordCount n
  | n <= 0 = 0
  | otherwise = (n + 63) `quot` 64

emptyBV :: Int -> BitVec
emptyBV n = BitVec n (U.replicate (wordCount n) 0)

fullBV :: Int -> BitVec
fullBV n
  | n <= 0 = emptyBV n
  | otherwise =
      let wc = wordCount n
          remBits = n .&. 63
          lastWord = if remBits == 0 then complement 0 else bit remBits - 1
       in BitVec n $
            U.generate wc $ \i ->
              if i == wc - 1 then lastWord else complement 0

singletonBV :: Int -> Int -> BitVec
singletonBV n ix = runST $ do
  mv <- UM.replicate (wordCount n) 0
  let (w, b) = ix `quotRem` 64
  when (w < UM.length mv) $
    UM.write mv w (bit b)
  frozen <- U.freeze mv
  pure (BitVec n frozen)

fromWordsBV :: Int -> U.Vector Word64 -> BitVec
fromWordsBV n ws = BitVec n ws

orBV :: BitVec -> BitVec -> BitVec
orBV (BitVec n a) (BitVec _ b) = BitVec n (U.zipWith (.|.) a b)

andBV :: BitVec -> BitVec -> BitVec
andBV (BitVec n a) (BitVec _ b) = BitVec n (U.zipWith (.&.) a b)

diffBV :: BitVec -> BitVec -> BitVec
diffBV (BitVec n a) (BitVec _ b) =
  BitVec n (U.zipWith (\x y -> x .&. complement y) a b)

nullBV :: BitVec -> Bool
nullBV (BitVec _ ws) = U.all (== 0) ws

countBV :: BitVec -> Int
countBV (BitVec _ ws) = U.foldl' (\acc w -> acc + popCount w) 0 ws

memberBV :: Int -> BitVec -> Bool
memberBV ix (BitVec _ ws) =
  let (w, b) = ix `quotRem` 64
   in w < U.length ws && testBit (ws U.! w) b

toListBV :: BitVec -> [Int]
toListBV (BitVec _ ws) = go 0 0
  where
    n = U.length ws

    go !i !base
      | i >= n = []
      | otherwise = bitsOf base (ws U.! i) ++ go (i + 1) (base + 64)

    bitsOf _ 0 = []
    bitsOf !base w =
      let b = countTrailingZeros w
          w' = w .&. (w - 1)
       in (base + b) : bitsOf base w'
