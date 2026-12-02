module Main (main) where

import Tarai
import Test.Tasty
import Test.Tasty.HUnit

args :: Int -> (Int, Int, Int)
args n = (2 * n, n, 0)

uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (a, b, c) = f a b c

main :: IO ()
main = defaultMain $ testGroup "tarai"
  [ testCase "all variants agree with spec on small inputs" $
      sequence_
        [ assertEqual (show (x, y, z) <> " " <> name) (spec x y z) (impl x y z)
        | (name, impl) <- variants
        , x <- [-2 .. 8], y <- [-2 .. 8], z <- [-2 .. 8]
        , not (eager name) || x - y <= 6
        ]
  , testGroup "taraiCountStrict" $
      [ testCase ("n=" <> show n) $ taraiCountStrict `uncurry3` args n @?= (c, 2 * n)
      | (n, c) <- [(1, 8), (2, 13), (3, 28), (4, 49), (5, 76), (6, 109), (7, 148)]
      ]
  , testGroup "taraiCount" $
      [ testCase ("n=" <> show n) $ taraiCount `uncurry3` args n @?= (c, 2 * n)
      | (n, c) <- [(8, 193), (10, 301), (100, 30001), (1000, 3000001)]
      ]
  , testGroup "eager tarai'Count" $
      [ testCase ("n=" <> show n) $ tarai'Count `uncurry3` args n @?= (c, 2 * n)
      | (n, c) <- [(1, 9), (2, 53), (3, 673), (4, 12605), (5, 343073), (6, 12604861)]
      ]
  , testCase "tarai 20000 10000 0" $ tarai 20000 10000 0 @?= 20000
  ]
  where
    variants =
      [ ("taraiTuple", \x y z -> taraiTuple (x, y, z))
      , ("tarai", tarai)
      , ("taraiFix", taraiFix)
      , ("tarai'", tarai')
      , ("taraiCountStrict", \x y z -> snd (taraiCountStrict x y z))
      , ("taraiCount", \x y z -> snd (taraiCount x y z))
      , ("tarai'Count", \x y z -> snd (tarai'Count x y z))
      ]
    eager = (`elem` ["tarai'", "tarai'Count"])
