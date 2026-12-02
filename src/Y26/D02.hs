module Y26.D02 where

import           Imports

data State = State
    { distance  :: Int
    , waypoints :: String
    } deriving (Show)

solve :: String -> String -> Int
solve ws =
      distance
    . foldl'
        (\State{distance, waypoints} x ->
            let (dropped, remaining) = break (== x) (drop 1 waypoints)
            in State
                { distance  = 1 + distance + length dropped
                , waypoints = remaining}
        )
        (State{distance = 0, waypoints = ws})
    . head
    . lines

-- $> "r" & Y26.D02.solve1
solve1, solve2 :: String -> Int
solve1 = solve (cycle "roygbv")
solve2 = solve (cycle "roygbv") . (rearrange "roygbv")
  where
    rearrange fs = sortOn $ Down . (`elemIndex` rotateFirstToLast fs)
    rotateFirstToLast = drop 1 <> take 1
