module Puzzle2 where

    generateStr :: String
    generateStr = (concat . repeat) "roygbv"

    calculateDistance :: String -> Int
    calculateDistance s = calculateHelper s generateStr 0
        where
            calculateHelper :: String -> String -> Int -> Int
            calculateHelper "" _ d = d
            calculateHelper (c:cs) (t:ts) d
                | c == t = calculateHelper cs ts (d+1)
                | otherwise = calculateHelper (c:cs) ts (d+1)