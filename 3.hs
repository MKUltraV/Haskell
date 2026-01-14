data Shape = Circle	Float Float Float | 
			 Rectangle Float Float Float Float 
    deriving (Show, Eq, Ord)

area :: Shape -> Float
area (Circle r _ _) = pi * r * r
area (Rectangle h w _ _) = h * w

isRound :: Shape -> Bool
isRound (Circle _ _ _) = True
isRound (Rectangle _ _ _ _) = False

--- EXERCISE 1 
overlaps :: Shape -> Shape -> Bool
--- Apskaiciuojame atstuma tarp centru ir ivertiname ar maziau negu spinduliu suma
overlaps (Circle r1 x1 y1) (Circle r2 x2 y2) = sqrt ((x1 - x2) ** 2 + (y1 - y2) ** 2) <= r1 + r2


overlaps (Rectangle h1 w1 x1 y1) (Rectangle h2 w2 x2 y2) =
    not (x1+w1 < x2 ---R1 kaireje R2 (true kai neliecia)
	|| x2+w2 < x1  --- R2 kaireje R1
	|| y1+h1 < y2 --- R1 zemiau R2
	|| y2+h2 < y1) --- R2 zemiau R1
	
	
overlaps (Circle r cx cy) (Rectangle h w rx ry) =
    let 
        closestX = max rx (min cx (rx+w)) --- randame arciausia circle taska prie keturkampio
        closestY = max ry (min cy (ry+h))
        dx = cx - closestX --- atstumas nuo apskritimo centro iki artimiausio keturkampio tasko
        dy = cy - closestY
    in (dx*dx + dy*dy) <= r*r --- keliame kvadratu kad nereiktu imti saknies

-- Rectangle–Circle 
overlaps rect@(Rectangle _ _ _ _) circ@(Circle _ _ _) =
    overlaps circ rect
	
--- EXERCISE 2
-- anyfilter - ar po filter bent vienas egzistuoja
anyfilter :: (a -> Bool) -> [a] -> Bool
anyfilter p xs = not (null (filter p xs))

-- allfillter - ar po filter visi egzistuoja
allfilter :: (a -> Bool) -> [a] -> Bool
allfilter p xs = length (filter p xs) == length xs

-- any: map'inam kad sarasas butu logines reiksmes, ir OR'inam visus
anymap :: (a -> Bool) -> [a] -> Bool
anymap p xs = foldr (\x y -> x || y) False (map p xs)

-- all: map'inam kad sarasas butu logines reiksmes, ir AND'inam visus
allmap :: (a -> Bool) -> [a] -> Bool
allmap p xs = foldr (&&) True (map p xs)

--- EXERCISE 3
unzipfold :: [(a,b)] -> ([a],[b])
unzipfold = foldr (\(x,y) (xs,ys) -> (x:xs, y:ys)) ([],[]) 
			-- paimame sarasa po du elementus ir graziname du sarasus
			-- ([],[]) [(1,10),(2,20),(3,30)] -> ([1,2,3],[10,20,30])

--- EXERCISE 4
lengthmap :: [a] -> Int
lengthmap = sum . map (\_ -> 1) --- kiekviena elementa paverciame i vieneta ir sudedame

--- einame pro elementus ir i accumulator pridedame 1
lengthfold :: [a] -> Int
lengthfold = foldr (\_ acc -> acc + 1) 0

--- EXERCISE 5
ff :: Integer -> [Integer] -> Integer
ff maxNum = sumUntilBound maxNum . map (*10) . filter (>=0)
  where
    sumUntilBound :: Integer -> [Integer] -> Integer
    sumUntilBound _ [] = 0
    sumUntilBound bound (x:xs)
      | x > bound = 0
      | otherwise = x + sumUntilBound (bound - x) xs



square:: Integer -> Integer
square x = x*x
--- EXERCISE 6   		f 0 + f 1 + ... + f n
total :: (Integer -> Integer) -> Integer -> Integer
total f = sum . map f . (\n -> [0..n])

--- EXERCISE 7   iter 2 f = f . f.
iter :: Integer -> (a -> a) -> (a -> a)
iter n f
  | n <= 0    = id
  | otherwise = f . iter (n-1) f


iter2 :: Integer -> (a -> a) -> (a -> a)
iter2 n f
  | n <= 0    = id
  | otherwise = foldr (.) id (replicate (fromInteger n) f) -- replicate reikia kad butu Int.


--- EXERCISE 8 - split "Spy"
splits :: [a] -> [([a],[a])]
splits xs = [ splitAt i xs | i <- [0 .. length xs] ]