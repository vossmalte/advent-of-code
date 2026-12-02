module Solve where

waypointsInitial = cycle "roygbv"

solve :: String -> Int
solve = solveAcc 0 waypointsInitial

solveAcc acc waypoints [] = acc
solveAcc acc (_ : waypoints) (instruction : restProgram) = solveAcc (acc + 1 + length steps) nextWaypoints restProgram
  where
    (steps, nextWaypoints) = break (== instruction) waypoints
