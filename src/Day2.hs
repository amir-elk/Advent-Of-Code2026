{- HLINT ignore "Use tuple-section" -}
module Day2 where

import AoCPrelude ( runDay, State, put, get, elemIndex, fromMaybe, evalState, gets, fromListWith, maximumBy)

-- wanted to have all imports come from prelude but i want this qualified so idk
import qualified Data.Map as M

egInput :: [Char]
egInput = "oygbvroygbvroygb"

distance :: Char -> Char -> Int
distance x y = if x == y then 6 else (getIndex y - getIndex x) `mod` 6
                where getIndex x' = fromMaybe (error $ show x') (elemIndex x' "roygbv")

-- using (Char, Int) as need to keep track of where robot is && dist moved so far
passState :: [Char] -> State (Char, Int) Int
passState [] = gets snd
passState (next:xs) = do
    (curr, dist) <- get
    let diff = distance curr next
    put (next, dist+diff)
    passState xs

-- the actual input uses \n for an amazing reason so have to strip
task1 :: [Char] -> Int
task1 xs = evalState (passState (filter (/= '\n') xs)) ('r', 0)

-- >>> task1 egInput
-- 16

-- idea: greedy algorithm that takes from frequency map of input

findBest :: M.Map Char Int -> String
findBest initMap = getNext initMap ""
    
getNext :: M.Map Char Int -> String -> String
getNext m s
    | M.null $ M.filter (>0) m = s
    | otherwise = let max' = getMax ((\x -> s ++ pure (fst x)) <$> M.toList m) in
        getNext (clean $ M.alter (fmap (\x -> x-1)) (last max') m) (s ++ [last max'])
            where
                getMax :: [String] -> String
                getMax = maximumBy (\x y -> compare (task1 x) (task1 y))
                clean :: M.Map Char Int -> M.Map Char Int
                clean = liftA2 M.intersection (M.filter (>0)) id

task2 :: String -> Int
task2 = task1 . findBest . fromListWith (+) . fmap (\x -> (x, 1)) . filter (/= '\n')

-- >>> task2 "roygbvroygbvroygbv"
-- 103

runtask1 :: IO Int
runtask1 = runDay 2 task1

runtask2 :: IO Int
runtask2 = runDay 2 task2
