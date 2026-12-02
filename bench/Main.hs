module Main (main) where

import Criterion.Main
import Tarai

lazyVariants, eagerVariants :: [(String, Int -> Int -> Int -> Int)]
lazyVariants =
  [ ("taraiTuple", \x y z -> taraiTuple (x, y, z))
  , ("tarai", tarai)
  , ("taraiFix", taraiFix)
  ]
eagerVariants =
  [ ("tarai'", tarai')
  , ("tarai'Fix", tarai'Fix)
  ]

cases :: [(String, Int -> Int -> Int -> Int)] -> [Int] -> [Benchmark]
cases vs ns =
  [ bgroup name [bench ("n=" <> show n) $ whnf (f (2 * n) n) 0 | n <- ns]
  | (name, f) <- vs
  ]

main :: IO ()
main = defaultMain
  [ bgroup "lazy" $
      cases lazyVariants [100, 1000, 10000]
        <> [bgroup "taraiCount" [bench ("n=" <> show n) $ nf (taraiCount (2 * n) n) 0 | n <- [100, 1000]]]
  , bgroup "eager" $
      cases eagerVariants [3, 4, 5]
        <> [bgroup "tarai'Count" [bench ("n=" <> show n) $ nf (tarai'Count (2 * n) n) 0 | n <- [3, 4, 5]]]
  ]
