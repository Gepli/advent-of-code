module Puzzle1 where
    
    fuelCalculator :: (RealFrac a, Integral b) => [a] -> b
    fuelCalculator [] = error "No list provided!"
    fuelCalculator xs = sum (map (\x -> (floor (x / 3.0)) - 2) xs)