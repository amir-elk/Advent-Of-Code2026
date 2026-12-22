module Day3 where

import AoCPrelude ( runDay, fromMaybe )

(!?) :: (Ord a1, Num a1, Foldable t) => t a2 -> a1 -> Maybe a2
xs !? n
  | n < 0     = Nothing
  | otherwise = foldr (\x r k -> case k of
                                   0 -> Just x
                                   _ -> r (k-1)) (const Nothing) xs n

egInput :: String
egInput = "#######\n\
          \#######\n\
          \#######\n\
          \#######\n\
          \#######\n\
          \#######\n\
          \#######"

findSquaresAt :: [[Char]] -> (Int, Int) -> [Int]
findSquaresAt grid (row, col) = filter (/= 0) $ do
    x <- [1..1000] -- not sure how to do this lazily, MaybeT?
    if and [isHash  row     col,
            isHash (row+x)  col,
            isHash  row    (col+x),
            isHash (row+x) (col+x)] then pure x else pure 0
        where
            isHash :: Int -> Int -> Bool
            isHash a b = fromMaybe '.' ((grid !? a) >>= (!? b)) == '#'

findSquares :: [[Char]] -> [Int]
findSquares grid = do
    row <- [0..length grid - 1]
    col <- [0..length (head grid) - 1]
    findSquaresAt grid (row,col)

task1 :: String -> Int
task1 = length . findSquares . lines

-- >>> task1 egInput
-- 91

rotations :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
rotations (row, col) (x,y) = [(row, col), (row+x, col+y), (row+x-y, col+y+x), (row-y, col+x)]

findSquaresAt' :: [[Char]] -> (Int, Int) -> [(Int,Int)]
findSquaresAt' grid (row, col) = filter (\(a,b) -> not $ a == 0 && b == 0) $ do
    x <- [-200..200]
    y <- [-200..200]
    if all isHash $ rotations (row, col) (x,y) then pure (x,y) else pure (0,0)
        where
            isHash :: (Int, Int) -> Bool
            isHash (a,b) = fromMaybe '.' ((grid !? a) >>= (!? b)) == '#'

findSquares' :: [[Char]] -> [(Int,Int)]
findSquares' grid = do
    row <- [0..length grid - 1]
    col <- [0..length (head grid) - 1]
    findSquaresAt' grid (row,col)

-- it finds a square foreach point on the square so just div 4 :)
task2 :: String -> Int
task2 = (`div` 4) . length . findSquares' . lines

-- >>> task2 egInput
-- 196

runtask1 :: IO Int
runtask1 = runDay 3 task1

runtask2 :: IO Int
runtask2 = runDay 3 task2
