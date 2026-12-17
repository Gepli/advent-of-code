module Puzzle3 where

    {-
        1 main function
        1 function to find all # in a row, storing them in a list
        1 function to make these into all 3-tuples (a, b, distance [a-b]), from a list
        1 function to check n-th row k-th char == '#' (if both a and b return True, then it's a square)
    -}


    mapSquareCalc :: [String] -> Int
    mapSquareCalc [] = error "Empty map provided."
    mapSquareCalc xs = mapSquareHelper xs 0
        where
            mapSquareHelper :: [String] -> Int -> Int
            mapSquareHelper [] acc = acc
            mapSquareHelper (x:xs) acc = mapSquareHelper xs (acc + getLineSquares x)
    
    mapLineSquares :: String -> [(Int, Int)]
    mapLineSquares x = calculateSquares (getLineSquaresHelper x [] 1)
        where
            getLineSquaresHelper :: String -> [Int] -> Int -> [Int]
            getLineSquaresHelper "" acc _ = acc
            getLineSquaresHelper (c:cs) acc counter
                | c == '#' = getLineSquaresHelper cs (counter : acc) (counter + 1)
                | otherwise = getLineSquaresHelper cs acc (counter + 1)
    
    makePairs :: [Int] -> [(Int, Int)]
    makePairs xs = [(i, j) | i <- xs, j <- xs, i /= j, i < j]

    calculateSquares :: [(Int, Int)] -> Int
    calculateSquares xs = calculateSquaresHelper xs 0
        where
            calculateSquaresHelper [] acc = acc
            calculateSquaresHelper (x:xs) acc = 