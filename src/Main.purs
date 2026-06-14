module Main where

import Prelude
import Data.Array (range, filter) 
import Data.Foldable (sum, any) 
import Effect (Effect) 
import Effect.Console (logShow) 

-- 素数判定: 2～n-1 に割り切る数が「無ければ」素数
isPrime :: Int -> Boolean 
isPrime n 
  | n < 2   = false 
  | n == 2  = true 
  | otherwise = not (any (\d -> n `mod` d == 0) (range 2(n-1)))

main :: Effect Unit 
main = do 
  logShow (sum (filter isPrime (range 2 999))) 

