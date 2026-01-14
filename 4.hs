import Prelude hiding ((<*>))

-- EXERCISE 1
data GTree a = Leaf a | Gnode [GTree a]
	deriving (Show, Eq, Functor)

depth :: GTree a -> Int
depth (Leaf _)    = 0
depth (Gnode ts)  = 1 + maximum (map depth ts)

occurs :: Eq a => a -> GTree a -> Bool
occurs x (Leaf y)   = x == y
occurs x (Gnode ts) = any (occurs x) ts

mapGTree :: (a -> b) -> GTree a -> GTree b
mapGTree f (Leaf x)   = Leaf (f x)
mapGTree f (Gnode ts) = Gnode (map (mapGTree f) ts)


-- EXERCISE 2
type Var = Char
type Ops a = [a] -> a

data Expr a = 
	Lit a 
	| EVar Var
	| Op (Ops a) [Expr a]

type Valuation a = Var -> a

eval :: Valuation a -> Expr a -> a
eval _   (Lit x)   = x
eval env (EVar v)  = env v
eval env (Op f es) = f (map (eval env) es)

-- EXERCISE 3
splits :: [a] -> [([a],[a])]
splits xs = [ splitAt i xs | i <- [0 .. length xs] ]

type RegExp = String -> Bool

epsilon :: RegExp
epsilon = ( == "")

char :: Char -> RegExp
char ch = (==[ch])

(|||) :: RegExp -> RegExp -> RegExp
e1 ||| e2 = \x -> e1 x || e2 x

(<*>) :: RegExp -> RegExp -> RegExp
e1 <*> e2 = \x ->
  or [ e1 y && e2 z | (y,z) <- splits x ]

star :: RegExp -> RegExp
star p = epsilon ||| (p <*> star p)

option :: RegExp -> RegExp
option p = epsilon ||| p

plus :: RegExp -> RegExp
plus p = p <*> star p

-- EXERCISE 4
data Result a = OK a | Error String
	deriving (Show, Eq, Functor)

composeResult :: (a -> Result b) -> (b -> Result c) -> (a -> Result c)
composeResult f g x =
  case f x of
    Error msg -> Error msg
    OK y -> g y

-- EXERCISE 5
primes :: [Integer]
primes = sieve [2..]

sieve :: [Integer] -> [Integer]
sieve (x:xs) = x : sieve [y | y <- xs, y `mod` x > 0]

evensUpTo :: Integer -> [Integer]
evensUpTo n = [x | x <- [4..n], even x]

goldbachSums :: Integer -> [Integer]
goldbachSums n =
  [ p + q
  | p <- takeWhile (<= n) primes
  , q <- takeWhile (<= n) primes
  , p + q <= n
  , even (p + q)
  ]

goldbach :: Integer -> Bool
goldbach n =
  all (`elem` goldbachSums n) (evensUpTo n)

-- EXERCISE 6

data Stream a = Cons a (Stream a)
	deriving (Show, Eq, Functor)

streamToList :: Stream a -> [a]
streamToList (Cons x xs) = x : streamToList xs

streamIterate :: (a -> a) -> a -> Stream a
streamIterate f x = Cons x (streamIterate f (f x))

streamInterleave :: Stream a -> Stream a -> Stream a
streamInterleave (Cons x xs) (Cons y ys) =
  Cons x (Cons y (streamInterleave xs ys))


