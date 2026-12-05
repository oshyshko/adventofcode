module Y26.D03 where

import qualified Data.Set as S

import           Geom.XY
import           Imports

solve :: ([XY] -> Bool) -> String -> Int
solve f s =
    let xys = lines s
            & zip [0..]
            & concatMap (\(y,row) ->
                  zip [0..] row
                & concatMap (\(x,v) ->
                    if v == '#' then [XY x y] else []))
            & S.fromList
    in xys
        & S.toList
        & tuples 2
        & filter f
        & map (\[p0, p1] ->
            let ps = rect p0 p1
            in if all (`S.member` xys) $ rect p0 p1
                then Just (sort ps) else Nothing)
        & catMaybes
        & S.fromList
        & length
  where
    --    0 1 2 3
    --  0     1
    --  1 0
    --  2       #
    --  3   #
    rect :: XY -> XY -> [XY]
    rect p0 p1 =
        let d = (p1 - p0) * XY 1 (-1) & xySwap
        in sort [p0, p1, p1 + d, p0 + d]

solve1, solve2 :: String -> Int
solve1 = solve (\[(XY _ y0), (XY _ y1)] -> y0 == y1)
solve2 = solve (const True)

