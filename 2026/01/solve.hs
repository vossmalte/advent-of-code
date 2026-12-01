module Solve where
import Data.List (group, sortOn, sort)

solve = product . take 3 . reverse . map head . sortOn length . group . sort
solve2 = product . take 3 . map head . sortOn length . group . sort
