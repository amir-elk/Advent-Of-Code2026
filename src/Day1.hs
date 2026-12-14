{- HLINT ignore "Use tuple-section" -}
module Day1 where

import AoCPrelude ( runDay, sortBy, fromListWith, toList, (.>) )


egInput :: String
egInput = "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76"

-- this is how haskell was meant to be written
toOrderedFreqs :: String -> [(Int, Int)]
toOrderedFreqs = lines .>
        fmap toIntMap .>
        fromListWith (+) .> -- make a frequency map
        toList .>
        sortBy (\(_,x) (_,y) -> compare x y) -- compare snd
            where
            toIntMap :: String -> (Int, Int)
            toIntMap = (\x -> (x,1)) . read


task1 :: String -> Int
task1 = toOrderedFreqs .>
        reverse .>
        fmap fst .>
        take 3 .>
        product
        

-- >>> task1 egInput
-- 186276

task2 :: String -> Int
task2 = toOrderedFreqs .>
        fmap fst .>
        take 3 .>
        product

-- >>> task2 egInput
-- 193050

runtask1 :: IO Int
runtask1 = runDay 1 task1

runtask2 :: IO Int
runtask2 = runDay 1 task2
