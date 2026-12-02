module Main (main) where

import Criterion.Main
import Tarai

cases :: [(String, Int -> Int -> Int -> a)] -> (a -> ()) -> [Int] -> [Benchmark]
cases vs force ns =
  [ bgroup name [bench ("n=" <> show n) $ whnf (force . f (2 * n) n) 0 | n <- ns]
  | (name, f) <- vs
  ]

main :: IO ()
main = defaultMain
  [ bgroup "lazy" $
      cases
        [ ("taraiTuple", \x y z -> taraiTuple (x, y, z))
        , ("tarai", tarai)
        , ("taraiFix", taraiFix)
        ]
        (`seq` ())
        [100, 1000, 10000]
        <> cases
          [("taraiCount", taraiCount)]
          (\(c, v) -> c `seq` v `seq` ())
          [100, 1000]
  , bgroup "eager" $
      cases [("tarai'", tarai')] (`seq` ()) [3, 4, 5]
        <> cases [("taraiCountStrict", taraiCountStrict), ("tarai'Count", tarai'Count)] (\(c, v) -> c `seq` v `seq` ()) [3, 4, 5]
  ]
