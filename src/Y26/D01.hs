module Y26.D01 where

import qualified Data.Map.Strict as M

import           Imports
import           Util

solve1, solve2 :: String -> Int
solve1 = solve flip
solve2 = solve id

solve :: a ~ Int => ((a -> a -> Ordering) -> a -> a -> Ordering) -> String -> a
solve d =
      product
    . map fst
    . take 3
    . sortBy (d compare `on` snd)
    . M.toList
    . frequencies
    . map read
    . lines
