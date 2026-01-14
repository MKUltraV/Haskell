-- Andrius Sinkunas
-- Exercise set 1

-- Exercise 1 -  returns average value

-- Defining using literals
nAnd1::Bool->Bool->Bool
nAnd1 True True = False
nAnd1 _ _ = True

-- Defining using Boolean functions
nAnd1_1::Bool->Bool->Bool
--nAnd1_1 x y = not (x && y)
nAnd1_1 x True = not (x)
nAnd1_1 _ False = True

-- Defining using truth table
nAnd1_2::Bool->Bool->Bool
nAnd1_2 True True = False
nAnd1_2 True False = True
nAnd1_2 False True = True
nAnd1_2 False False = True

-- Exercise 2
nDigits::Integer->Int
nDigits x
  | x >= 0 = length (show x)
  | otherwise = length (show (-x))

-- Exercise 3
nRoots::Float->Float->Float->Int
nRoots a b c
  | a == 0.0  = error "the first argument should be non-zero!"
  | disc > 0  = 2
  | disc == 0 = 1
  | disc < 0  = 0
  where
    disc = b * b - 4 * a * c

-- Exercise 4
smallerRoot::Float->Float->Float->Float
smallerRoot a b c
  | a == 0.0 = error "the first argument should be non-zero!"
  | nRoots a b c == 0 = error "no roots"
  | otherwise = ((-b) - sqrt (b*b - 4*a*c)) / (2*a)

largerRoot::Float->Float->Float->Float
largerRoot a b c
  | a == 0.0 = error "the first argument should be non-zero!"
  | nRoots a b c == 0 = error "no roots"
  | otherwise = ((-b) + sqrt (b*b - 4*a*c)) / (2*a)

-- Exercise 5
power2::Integer->Integer
power2 n
  | n < 0 = 0
  | n == 0 = 1
  | otherwise = 2 * power2 (n-1)

-- Exercise 6
mult::Integer->Integer->Integer
mult m n
  | n > 0 = m + mult m (n-1)
  | n == 0 = 0
  | n < 0 = - mult m (-n)

-- Exercise 7
prod::Integer->Integer->Integer
prod m n
  | m > n = error "m must be smaller than n"
  | m == n = n
  | otherwise = m * prod (m+1) n

-- factorial redefined
fact::Integer->Integer
fact 0 = 1
fact n
--  | n == 0 = 1
  | n > 0 = prod 1 n
  | otherwise = error "Only defined for natural numbers"  