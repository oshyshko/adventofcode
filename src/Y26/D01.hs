module Y26.D01 where

import qualified Data.Map.Strict as M

import           Imports
import           Util

solve :: a ~ Int => ((a -> a -> Ordering) -> a -> a -> Ordering) -> String -> a
solve d =
        lines
    <&> map read
    <&> frequencies @Int @Int
    <&> M.toList
    <&> sortBy (d compare `on` snd)
    <&> take 3
    <&> map fst
    <&> product

solve1, solve2 :: String -> Int
solve1 = solve flip
solve2 = solve id
