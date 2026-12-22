module Checker (checkTable) where

import Data.Map as M hiding (foldr)
import Structures
    
    
checkTable :: NanpreTable -> Bool
checkTable t = 
  checkRaws t && checkColumns t && checkBlocks t


-- 入力が不正ならとりあえずFalseを返す
checkRaw :: NanpreTable -> Int -> Bool
checkRaw t y 
  | y `elem` [0..8] =
      let initCount = M.fromList [(i, 0) | i <- [1..9]] in
      all ((== 1) :: Int -> Bool)
        (foldr
        (\x b -> update (\n -> Just $ n + 1) (t ! (x, y)) b)
        initCount
        [0..8])
  | otherwise = False

checkRaws :: NanpreTable -> Bool
checkRaws t = 
  all (checkRaw t) [0..8]
  
checkColumn :: NanpreTable -> Int -> Bool
checkColumn t x
  | x `elem` [0..8] =
      let initCount = M.fromList [(i, 0) | i <- [1..9]] in
      all ((== 1) :: Int -> Bool)
        (foldr
        (\y b -> update (\n -> Just $ n + 1) (t ! (x, y)) b)
        initCount
        [0..8])
  | otherwise = False
  
checkColumns :: NanpreTable -> Bool
checkColumns t = 
  all (checkColumn t) [0..8]

-- x方向に012, y方向に１つ動いて 345, さらに動いて 678
checkBlock :: NanpreTable -> Int -> Bool
checkBlock t bi
  | bi `elem` [0..8] =
      let initCount = M.fromList [(i, 0) | i <- [1..9]] in
      all ((== 1) :: Int -> Bool)
        (foldr
        (\subi b -> update (\n -> Just $ n + 1) (t ! (bi `mod` 3 * 3 + subi `mod` 3, bi `div` 3 * 3 + subi `div` 3)) b)
        initCount
        [0..8])
  | otherwise = False
  
checkBlocks :: NanpreTable -> Bool
checkBlocks t =
  all (checkBlock t) [0..8]