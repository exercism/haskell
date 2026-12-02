module EliudsEggs (eggCount) where

eggCount :: Int -> Int
eggCount 0 = 0
eggCount x = (if odd x then 1 else 0) + eggCount (x `div` 2)
