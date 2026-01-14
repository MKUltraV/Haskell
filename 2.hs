import Data.List (delete)
import Data.Char

-- Andrius Sinkunas
-- Exercise set 2

-- Exercise 1
average :: [Float] -> Float
average [] = 0
average avg = sum avg / fromIntegral (length avg)

-- Exercise 2
divides :: Integer -> [Integer]
--divides 0 = error "Infinite"
divides n = dividesRec (abs n) 1
 where
   dividesRec :: Integer -> Integer -> [Integer]
   dividesRec n i
	| i > n = []
	| n `mod` i == 0 = i : dividesRec n (i+1)
	| otherwise = dividesRec n (i+1)

dividesList :: Integer -> [Integer]
dividesList xs = [ x | x <- [1..(abs xs)], xs `mod` x  == 0 ]

isPrime :: Integer -> Bool
isPrime n
	| dividesList n == [1, n] = True
	| otherwise = False

-- Exercise 3
prefix ::  String -> String -> Bool
prefix [] _ = True
prefix _ [] = False
prefix (x:xs) (y:ys) = x == y && prefix xs ys

substring :: String -> String -> Bool
substring _ [] = False
substring xs ys = prefix xs ys || substring xs (tail ys)
	 
	
-- Exercise 4
permut :: [Integer] -> [Integer] -> Bool
permut [] [] = True
permut [] _  = False
permut _  [] = False
permut (x:xs) ys =
    let ys' = delete x ys
    in  if ys' == ys
        then False
        else permut xs ys' 
		
-- Exercise 5
capitalise :: String -> String
capitalise xs = [toUpper x | x <-xs, x `elem` ['A'..'Z'] || x `elem` ['a'..'z']]

-- Exercise 6
itemTotal :: [(String, Float)] -> [(String, Float)]
itemTotal xs = foldl insertItem [] xs
  where
    insertItem :: [(String, Float)] -> (String, Float) -> [(String, Float)]
    insertItem [] (name, price) = [(name, price)]
    insertItem ((n,p):xs) (name, price)
        | n == name = (n, p + price) : xs
        | otherwise = (n,p) : insertItem xs (name, price)

itemDiscount :: String -> Integer -> [(String, Float)] -> [(String, Float)]
itemDiscount _ _ [] = []y
itemDiscount item disc ((name, price):xs)
    | item == name = (name, price * discountFactor) : itemDiscount item disc xs
    | otherwise    = (name, price)                  : itemDiscount item disc xs
  where
    discountFactor = (100 - fromIntegral disc) / 100
