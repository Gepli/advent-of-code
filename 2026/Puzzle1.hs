module Puzzle1 where
    import Data.List

    chooseHighestFreq :: (Num a, Eq a) => [a] -> a
    chooseHighestFreq [] = error "Empty list provided."
    chooseHighestFreq xs = product (map fst (take 3 (sortBy (\ (_,a) (_,b) -> compare b a ) (countAll xs))))

    count :: Eq a => a -> [a] -> Int
    count x =  length . filter (==x)


    countAll :: Eq a => [a] -> [(a, Int)]
    countAll as = countAllHelper as [] []
        where
            countAllHelper :: Eq a => [a] -> [a] -> [(a, Int)] -> [(a, Int)]
            countAllHelper [] _ xs = xs
            countAllHelper (a:as) us xs
                | a `elem` us = countAllHelper as us xs
                | otherwise = countAllHelper as (a:us) ((a, count a (a:as)):xs)