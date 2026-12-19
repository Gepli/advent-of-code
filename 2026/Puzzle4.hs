module Puzzle4 where

    -- messes up calculation on barcodeSolver

    barcodeSum :: [String] -> Int
    barcodeSum [] = error "No barcodes found!"
    barcodeSum ls = sum (map (\s -> barcodeSolver s) ls)

    barcodeSolver :: String -> Int
    barcodeSolver "" = error "Empty barcode!"
    barcodeSolver s = barcodeSolverHelper s 1
        where
            barcodeSolverHelper :: String -> Int -> Int
            barcodeSolverHelper s i
                | isBarcodePossible (map (\x -> Just x) (stringSplitter s i)) = i
                | otherwise = barcodeSolverHelper s (i+1)

    isBarcodePossible :: [Maybe String] -> Bool
    isBarcodePossible [] = True
    isBarcodePossible (Nothing:ls) = False
    isBarcodePossible [s] = True
    isBarcodePossible (s1:s2:ls) =  isBarcodePossible (createBarcode s1 s2 : ls)

    createBarcode :: Maybe String -> Maybe String -> Maybe String
    createBarcode Nothing _ = Nothing
    createBarcode _ Nothing = Nothing
    createBarcode (Just s1) (Just s2) = createBarcodeHelper s1 s2 ""
        where
            createBarcodeHelper :: String -> String -> String -> Maybe String
            createBarcodeHelper "" s2 acc = Just ((reverse acc) ++ s2)
            createBarcodeHelper s1 "" acc = Just ((reverse acc) ++ s1)
            createBarcodeHelper (c1:s1) (c2:s2) acc
                | c1 == c2 = createBarcodeHelper s1 s2 (c1 : acc)
                | c1 == '?' = createBarcodeHelper s1 s2 (c2 : acc)
                | c2 == '?' = createBarcodeHelper s1 s2 (c1 : acc)
                | otherwise = Nothing

    stringSplitter :: String -> Int -> [String]
    stringSplitter s i = stringSplitterHelper s i "" []
        where
            stringSplitterHelper :: String -> Int -> String -> [String] -> [String]
            stringSplitterHelper "" _ _ acc = acc
            stringSplitterHelper (c:s) len str acc
                | length str == len = stringSplitterHelper s len [c] (reverse str : acc)
                | otherwise = stringSplitterHelper s len (c:str) acc