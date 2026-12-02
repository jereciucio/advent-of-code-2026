checkpoints = cycle "roygbv"

distanceToPoint :: Char -> String -> Bool -> (Int, String)
distanceToPoint destination path@(current:next) firstPos
  | destination == current && not firstPos = (0, path)
  | otherwise = (1 + dist, last)
    where (dist, last) = distanceToPoint destination next False

travelProgram :: String -> String -> Int
travelProgram [] _ = 0
travelProgram (dest : remaining) path = pointDistance + travelProgram remaining nextPath
  where (pointDistance, nextPath) = distanceToPoint dest path True

main :: IO ()
main = do
  input <- readFile "input.txt"
  putStrLn $ "Solution 1: " ++ show (travelProgram (head (lines input)) checkpoints)
