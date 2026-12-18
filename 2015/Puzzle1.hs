module Puzzle1 where

    floorCounter :: String -> Int
    floorCounter s = floorCounterHelper s 0
        where
            floorCounterHelper :: String -> Int -> Int
            floorCounterHelper "" acc = acc
            floorCounterHelper (c:s) acc
                | c == '(' = floorCounterHelper s (acc + 1)
                | c == ')' = floorCounterHelper s (acc - 1)
                | otherwise = error "Unknown character!"