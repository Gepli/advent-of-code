module Puzzle3 where
    import Data.Bool

    mapSquareCalc :: [String] -> Int
    mapSquareCalc [] = error "Empty map provided."
    mapSquareCalc xs = calculateSquares $ addLineCount $ map makePairs $ map (\line -> findCharInString line '#') xs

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

    addLineCount ::  [[(Int, Int)]] -> [[(Int, Int, Int)]]
    addLineCount xs = addLineCountHelper xs 0 []
        where
            addLineCountHelper :: [[(Int, Int)]] -> Int -> [[(Int, Int, Int)]] -> [[(Int, Int, Int)]]
            addLineCountHelper [] _ acc = reverse acc
            addLineCountHelper (l:ls) i acc = addLineCountHelper ls (i+1) (map (\(x,y) -> (x,y,i)) l : acc)

    calculateSquares :: [[(Int, Int, Int)]] -> Int
    calculateSquares xs = calculateSquaresHelper xs 0
        where
            calculateSquaresHelper :: [[(Int, Int, Int)]] -> Int -> Int
            calculateSquaresHelper [] acc = acc
            calculateSquaresHelper (x:xs) acc = calculateSquaresHelper xs (acc + sum (map boolToNum $ map (\a -> isItemInMatrix a xs) x))

    isItemInMatrix :: Eq a => a -> [[a]] -> Bool
    isItemInMatrix _ [] = False
    isItemInMatrix a (x:xs)
        | a `elem` x = True
        | otherwise = isItemInMatrix a xs

    boolToNum :: Bool -> Int
    boolToNum True = 1
    boolToNum _ = 0