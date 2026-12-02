{-# LANGUAGE LambdaCase #-}
-- Transcribed from https://zenn.dev/nobsun/articles/tarai-function-a-la-carte
-- Renamed where the article reuses `tarai` / `f`; the two typo fixes are marked.
module Tarai
  ( Counter
  , Count
  , spec
  , taraiTuple
  , tarai
  , taraiFix
  , taraiF
  , taraiCountStrict
  , taraiCountStrictF
  , taraiCount
  , taraiCountF
  , tarai'
  , tarai'F
  , tarai'Count
  , tarai'CountF
  ) where

import Data.Function (fix)

-- article: f
spec :: Int -> Int -> Int -> Int
spec = \ case
    x -> \ case
        y -> \ case
            z | x <= y    -> y
              | y <= z    -> z
              | otherwise -> x

-- article: tarai (tuple version)
taraiTuple :: (Int, Int, Int) -> Int
taraiTuple (x,y,z) =
        if x > y then taraiTuple (taraiTuple (x - 1, y, z),
                                  taraiTuple (y - 1, z, x),
                                  taraiTuple (z - 1, x, y) )
                 else y

tarai :: Int -> Int -> Int -> Int
tarai = \ case
    x ->   \ case
        y ->  \ case
            z | x <= y    -> y
              | otherwise -> tarai (tarai (x - 1) y z)
                                   (tarai (y - 1) z x)
                                   (tarai (z - 1) x y)

-- article: tarai = fix taraiF
taraiFix :: Int -> Int -> Int -> Int
taraiFix = fix taraiF

{-# INLINE taraiF #-}
taraiF :: (Int -> Int -> Int -> Int)
       -> (Int -> Int -> Int -> Int)
taraiF f = \ case
    x ->      \ case
        y ->     \ case
            z | x <= y    -> y
              | otherwise -> f (f (x - 1) y z)
                               (f (y - 1) z x)
                               (f (z - 1) x y)

type Counter = Int
type Count = (,) Counter

-- article: first taraiCount / taraiCountF (irrefutable patterns not yet used)
taraiCountStrict :: Int -> Int -> Int -> Count Int
taraiCountStrict x y z = fix taraiCountStrictF (0,x) (0,y) (0,z)

taraiCountStrictF :: (Count Int -> Count Int -> Count Int -> Count Int)
                  -> (Count Int -> Count Int -> Count Int -> Count Int)
taraiCountStrictF f = \ case
    (a,x) ->       \ case
        (b,y) ->      \ case
            (c,z) | x <= y    -> (succ $ a + b, y)
                  | otherwise -> case f (f (0, x - 1) (0, y) (0, z))
                                        (f (0, y - 1) (0, z) (0, x))
                                        (f (0, z - 1) (0, x) (0, y)) of
                        (d,w) -> (succ $ a + b + c + d, w)

taraiCount :: Int -> Int -> Int -> Count Int
taraiCount x y z = fix taraiCountF (0,x) (0,y) (0,z)

-- Typo fix: the article omits `case` before `f (f ...) ... of`.
taraiCountF :: (Count Int -> Count Int -> Count Int -> Count Int)
            -> (Count Int -> Count Int -> Count Int -> Count Int)
taraiCountF f = \ case
    ~(a,x)      -> \ case
        ~(b,y)     -> \ case
            ~(c,z) | x <= y    -> (succ $! a + b, y)
                   | otherwise -> case f (f (0, x - 1) (0, y) (0, z))
                                         (f (0, y - 1) (0, z) (0, x))
                                         (f (0, z - 1) (0, x) (0, y)) of
                        ~(d,w) -> (succ $! a + b + c + d, w)

tarai' :: Int -> Int -> Int -> Int
tarai' = fix tarai'F

tarai'F :: (Int -> Int -> Int -> Int)
        -> (Int -> Int -> Int -> Int)
tarai'F f = \ case
    !x      -> \ case
        !y     -> \ case
            !z | x <= y    -> y
               | otherwise -> f (f (x - 1) y z)
                                (f (y - 1) z x)
                                (f (z - 1) x y)

tarai'Count :: Int -> Int -> Int -> Count Int
tarai'Count x y z = fix tarai'CountF (0,x) (0,y) (0,z)

-- Typo fix: the article's base case returns `(y, succ $! a + b + c)`, which
-- does not type-check; the pair is swapped to (count, value).
tarai'CountF :: (Count Int -> Count Int -> Count Int -> Count Int)
             -> (Count Int -> Count Int -> Count Int -> Count Int)
tarai'CountF f = \ case
    (!a,!x)        -> \ case
        (!b,!y)       -> \ case
            (!c,!z)  | x <= y    -> (succ $! a + b + c, y)
                     | otherwise -> case f (f (0, x - 1) (0, y) (0, z))
                                           (f (0, y - 1) (0, z) (0, x))
                                           (f (0, z - 1) (0, x) (0, y)) of
                        (!d,!w) -> (succ $! a + b + c + d, w)
