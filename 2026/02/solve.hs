module Main where
import Control.Exception (assert)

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
transformProgram program = concatMap (\color -> filter (== color) program) nextBestWaypoint

main = do
  assert (solve  "obbvb" == 16) (putStrLn "example1 ok")
  assert (solve  "roygbv" == 11) (putStrLn "example2 ok")
  assert (solve2  "roygbvroygbvroygbv" == 103) (putStrLn "example3 ok")
