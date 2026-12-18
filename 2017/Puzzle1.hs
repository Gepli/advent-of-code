module Puzzle1 where
    
    captchaCalc :: [Int] -> Int
    captchaCalc [] = error "No numbers provided!"
    captchaCalc (x:xs) = captchaCalcHelper (x:xs) x 0
        where
            captchaCalcHelper :: [Int] -> Int -> Int -> Int
            captchaCalcHelper [x] n acc
                | x == n = acc + n
                | otherwise = acc
            captchaCalcHelper (x:y:xs) n acc
                | x == n = captchaCalcHelper (y:xs) n (acc+n)
                | otherwise = captchaCalcHelper (y:xs) n acc