module Puzzle3 where

    {-
        maybe add line counter, with a function, that does it for a list, mapping it instead of make pairs (upgraded version of make pairs that makes truple and adds both nums and line number) - could maybe get full list, and map make pairs and adding the line count
        then when calculating, compare if a1 == a2, b1 == b2 and line2 = line1 - |a-b|
    -}


    mapSquareCalc :: [String] -> Int
    mapSquareCalc [] = error "Empty map provided."
    mapSquareCalc xs = calculateSquares (map makePairs (map (\line -> findCharInString line '#') xs))

    findCharInString :: String -> Char -> [Int]
    findCharInString s c = findCharInStringHelper s c [] 1
        where
            findCharInStringHelper :: String -> Char -> [Int] -> Int -> [Int]
            findCharInStringHelper "" _ acc _ = acc
            findCharInStringHelper (c1:s) c2 acc counter
                | c1 == c2 = findCharInStringHelper s c2 (counter : acc) (counter + 1)
                | otherwise = findCharInStringHelper s c2 acc (counter + 1)
    
    makePairs :: [Int] -> [(Int, Int)]
    makePairs xs = [(i, j) | i <- xs, j <- xs, i /= j, i < j]

    calculateSquares :: [[(Int, Int)]] -> Int
    calculateSquares xs = calculateSquaresHelper xs 0
        where
            calculateSquaresHelper xs acc = acc
            calculateSquaresHelper xs acc = 0 -- placeholder