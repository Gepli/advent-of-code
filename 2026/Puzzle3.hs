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

    addLineCount ::  [[(Int, Int)]] -> [([(Int, Int)], Int)]
    addLineCount xs = addLineCountHelper xs 0 []
        where
            addLineCountHelper :: [[(Int, Int)]] -> Int -> [([(Int, Int)], Int)] -> [([(Int, Int)], Int)]
            addLineCountHelper [] _ acc = reverse acc
            addLineCountHelper (l:ls) i acc = addLineCountHelper ls (i+1) ((l, i) : acc)

    calculateSquares :: [([(Int, Int)], Int)] -> Int
    calculateSquares xs = calculateSquaresHelper xs 0
        where
            calculateSquaresHelper :: [([(Int, Int)], Int)] -> Int -> Int
            calculateSquaresHelper [] acc = acc
            calculateSquaresHelper ((x, l):xs) acc = calculateSquaresHelper xs (acc + sum (map boolToNum $ map (\(a, b) -> isItemInMatrixLine (a, b) xs (l - (b - a))) x))

    isItemInMatrixLine :: (Int, Int) -> [([(Int, Int)], Int)] -> Int -> Bool
    isItemInMatrixLine _ [] _ = False
    isItemInMatrixLine a xs l = isItemInMatrixLineHelper a xs l 0
        where
            isItemInMatrixLineHelper :: (Int, Int) -> [([(Int, Int)], Int)] -> Int -> Int -> Bool
            isItemInMatrixLineHelper _ [] _ _ = False
            isItemInMatrixLineHelper a ((x, _):xs) l c
                | l /= c = isItemInMatrixLineHelper a xs l (c+1)
                | a `elem` x = True
                | otherwise = False

    boolToNum :: Bool -> Int
    boolToNum True = 1
    boolToNum _ = 0