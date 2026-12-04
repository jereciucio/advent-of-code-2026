-- This is horrible, I don't really know how to use Arrays in Haskell
-- (Just a newbie) and I don't want to use any complex third party
-- implementation either so I access these nested lists by index,
-- which is awful (O(N + M))
getPos :: (Int, Int) -> [String] -> Char
getPos _ [] = error "Error: received an empty treeMap"
getPos (x, y) treeMap
  | y < rows && x < columns = (treeMap !! y) !! x
  | otherwise = error "Error: invalid treeMap coordinates"
  where
    rows = length treeMap
    -- I know head should not be used, but AoC inputs are never
    -- malformed and monads scare me
    columns = length (head treeMap)


-- Check all square corners for the size specified. Will grow square
-- size until out of the map
checkSquares :: [String] -> Int -> Int -> Int -> Int
checkSquares treeMap x y size
  | cornersInBounds = if allTrees then 1 + next else next
  | otherwise =  0
    where
      rows = length treeMap
      columns = length (head treeMap)
      next = checkSquares treeMap x y (size + 1)
      tL = getPos (x, y) treeMap -- It should not be necessary to check topLeft, but let's be sure
      tR = getPos (x+size, y) treeMap
      bL = getPos (x, y+size) treeMap
      bR = getPos (x+size, y+size) treeMap
      cornersInBounds = (x + size) < columns && (y + size) < rows
      allTrees = and $ map (== '#') [tL, tR, bL, bR] -- Map fun!! It checks if all corners are '#'


-- Traverse each row (string) recursively. Takes current coordinates
-- and the whole treeMap for use in getPos inside
-- checkSquares. Returns the result of checkSquares
traverseRow :: [String] -> String -> Int -> Int -> Int
traverseRow _ [] _ _ = 0
traverseRow treeMap (char:rest) x y
  | char == '#' = checkSquares treeMap x y 1 + next
  | otherwise = next
  where next = traverseRow treeMap rest (x+1) y


-- Traverse the String list recursively, keeping track of row index
-- for usage in getPos down in the callstack. Returns the result from
-- the current row
traverseMap :: [String] -> [String] -> Int -> Int
traverseMap _ [] _ = 0
traverseMap treeMap (curr:rest) index = traverseRow treeMap curr 0 index + next
  where next = traverseMap treeMap rest (index + 1)

solveOne :: String -> String
solveOne input = "Result 1: " ++ show (traverseMap treeMap treeMap 0) ++ "\n"
  where treeMap = lines input

main :: IO ()
main = interact solveOne
