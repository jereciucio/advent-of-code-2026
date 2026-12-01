import Data.List

multiplyAll :: [Integer] -> Integer
multiplyAll [] = 1
multiplyAll (x:xs) = x * (multiplyAll xs)

top3 :: [[Integer]] -> [ Integer ]
top3 l = take 3 . map (\x -> x !! 0)  $ reverse $ sortOn length l

bot3 :: [[Integer]] -> [ Integer ]
bot3 l = take 3 . map (\x -> x !! 0) $ sortOn length l

parseCrateIds :: String -> [Integer]
parseCrateIds input  = map (read :: String -> Integer) $ lines input

groupCrateIds :: [Integer] -> [[Integer]]
groupCrateIds ids = group $ sort ids

solution1 :: String -> String
solution1 input = show . multiplyAll . top3 . groupCrateIds $ parseCrateIds input

solution2 :: String -> String
solution2 input = show . multiplyAll . bot3 . groupCrateIds $ parseCrateIds input

bothSolutions :: String -> String
bothSolutions input = "Solution 1: " ++ (solution1 input) ++ "\nSolution 2: " ++ (solution2 input) ++ "\n"

main :: IO ()
main = interact bothSolutions
