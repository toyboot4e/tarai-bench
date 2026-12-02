{-# LANGUAGE LambdaCase #-}
module Tarai
  ( spec
  , taraiTuple
  , tarai
  , taraiF
  , taraiFix
  , taraiCount
  , tarai'
  , tarai'F
  , tarai'Fix
  , Count
  , tarai'Count
  ) where

import Control.Monad.ST (ST, runST)
import Data.Function (fix)
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)

spec :: Int -> Int -> Int -> Int
spec x y z
  | x <= y    = y
  | y <= z    = z
  | otherwise = x

taraiTuple :: (Int, Int, Int) -> Int
taraiTuple (x, y, z) =
  if x <= y
    then y
    else taraiTuple (taraiTuple (x - 1, y, z), taraiTuple (y - 1, z, x), taraiTuple (z - 1, x, y))

tarai :: Int -> Int -> Int -> Int
tarai = \case
  x -> \case
    y | x <= y    -> const y
      | otherwise -> \case
          z -> tarai (tarai (x - 1) y z) (tarai (y - 1) z x) (tarai (z - 1) x y)

taraiF :: (Int -> Int -> Int -> Int) -> (Int -> Int -> Int -> Int)
taraiF rec x y z
  | x <= y    = y
  | otherwise = rec (rec (x - 1) y z) (rec (y - 1) z x) (rec (z - 1) x y)

taraiFix :: Int -> Int -> Int -> Int
taraiFix = fix taraiF

-- Call-by-need simulation: each argument is a memoised thunk, so a call is
-- counted only when (and the first time) its value is actually demanded.
newtype Thunk s = Thunk (ST s Int)

delay :: ST s Int -> ST s (Thunk s)
delay act = do
  ref <- newSTRef Nothing
  pure . Thunk $ readSTRef ref >>= \case
    Just v  -> pure v
    Nothing -> do
      v <- act
      writeSTRef ref (Just v)
      pure v

force :: Thunk s -> ST s Int
force (Thunk act) = act

taraiCount :: Int -> Int -> Int -> (Int, Int)
taraiCount x0 y0 z0 = runST $ do
  counter <- newSTRef (0 :: Int)
  let go x y z = do
        modifySTRef' counter succ
        vx <- force x
        vy <- force y
        if vx <= vy
          then pure vy
          else do
            a <- delay $ go (Thunk (pure (vx - 1))) y z
            b <- delay $ go (Thunk (pure (vy - 1))) z x
            c <- delay $ do
              z' <- delay (subtract 1 <$> force z)
              go z' x y
            go a b c
  v <- go (Thunk (pure x0)) (Thunk (pure y0)) (Thunk (pure z0))
  n <- readSTRef counter
  pure (n, v)

tarai' :: Int -> Int -> Int -> Int
tarai' !x !y !z
  | x <= y    = y
  | otherwise = tarai' (tarai' (x - 1) y z) (tarai' (y - 1) z x) (tarai' (z - 1) x y)

tarai'F :: (Int -> Int -> Int -> Int) -> (Int -> Int -> Int -> Int)
tarai'F rec !x !y !z
  | x <= y    = y
  | otherwise =
      let !a = rec (x - 1) y z
          !b = rec (y - 1) z x
          !c = rec (z - 1) x y
       in rec a b c

tarai'Fix :: Int -> Int -> Int -> Int
tarai'Fix = fix tarai'F

type Count = (,) Int

tarai'CountF :: (Int -> Int -> Int -> Count Int) -> (Int -> Int -> Int -> Count Int)
tarai'CountF rec !x !y !z
  | x <= y    = (1, y)
  | otherwise =
      let !(!a, !x') = rec (x - 1) y z
          !(!b, !y') = rec (y - 1) z x
          !(!c, !z') = rec (z - 1) x y
          !(!d, !w)  = rec x' y' z'
       in (succ $! a + b + c + d, w)

tarai'Count :: Int -> Int -> Int -> Count Int
tarai'Count = fix tarai'CountF
