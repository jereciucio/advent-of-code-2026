import Data.List (sortBy)

checkpoints = cycle "roygbv"

getIndex :: Char -> [Char] -> Int
getIndex c [] = error "The char is not in the string"
getIndex c (h:rest)
  | c == h = 0
  | otherwise = 1 + getIndex c rest

checkpointOrder :: Char -> Int
checkpointOrder c = getIndex c "rvbgyo"

checkpointComparison :: Char -> Char -> Ordering
checkpointComparison a b = compare (checkpointOrder a) (checkpointOrder b)

rearrangeProgram :: String -> String
rearrangeProgram program = sortBy (checkpointComparison) program


distanceToPoint :: Char -> String -> Bool -> (Int, String)
distanceToPoint destination path@(current:next) firstPos
  | destination == current && not firstPos = (0, path)
  | otherwise = (1 + dist, last)
    where (dist, last) = distanceToPoint destination next False

travelProgram :: String -> String -> Int
travelProgram [] _ = 0
travelProgram (dest : remaining) path = pointDistance + travelProgram remaining nextPath
  where (pointDistance, nextPath) = distanceToPoint dest path True

solveBoth :: String -> String
solveBoth input = "Solution 1: " ++ show (travelProgram trimmed checkpoints)
                  ++ "\nSolution 2: " ++ show (travelProgram (rearrangeProgram trimmed) checkpoints)
                  where trimmed = head (lines input)

main :: IO ()
main = interact solveBoth
