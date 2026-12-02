module Solve where

waypointsInitial = cycle "roygbv"

solve :: String -> Int
solve = solveAcc 0 waypointsInitial

solveAcc acc waypoints [] = acc
solveAcc acc (_ : waypoints) (instruction : restProgram) = solveAcc (acc + 1 + length steps) nextWaypoints restProgram
  where
    (steps, nextWaypoints) = break (== instruction) waypoints

solve2 = solveAcc 0 waypointsInitial . transformProgram

-- reverse but start at r
nextBestWaypoint = "rvbgyo"

transformProgram :: String -> String
transformProgram program = concat $ zipWith replicate count nextBestWaypoint
  where
    count = map (\color -> length $ filter (== color) program) nextBestWaypoint
