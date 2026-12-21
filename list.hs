-- what's the type of partition?
-- partition :: (t -> Bool) -> [t] -> ([t], [t])

-- what does partition do?
-- splits a list into a pair of lists by predicate, l contains elements where predicate is true, and r contains elements where predicate is false, keep the order

partition :: (t -> Bool) -> [t] -> ([t], [t])
partition p [] = ([], [])
partition p (x : xs)
  | p x = (x : l, r)
  | otherwise = (l, x : r)
  where
    (l, r) = partition p xs

filter :: (t -> Bool) -> [t] -> [t]
filter _ [] = []
filter p xs = fst $ partition p xs

qsort [] = []
qsort (hd : tl) = qsort l ++ [hd] ++ qsort r
  where
    (l, r) = partition (< hd) tl

-- look up type Ordering
-- what is it for?
-- Represents the result of comparing two ordered values

-- how many constructors are there?
-- 3 constructors such as LT (less tane), EQ (equal), GT (greater than)

-- how many ways can we pattern-match an Ordering value?
-- 5

point :: (Fractional t) => String -> t
point "A" = 4
point "B+" = 3.5
point "B" = 3
point "C+" = 2.5
point "C" = 2
point "D+" = 1.5
point "D" = 1
point "F" = 0

avg :: (Fractional t) => [t] -> t
avg [] = 0
avg xs = sum xs / sum [1 | _ <- xs]

gpa :: [String] -> Double
gpa = avg . map point . Main.filter (\x -> x /= "W")
