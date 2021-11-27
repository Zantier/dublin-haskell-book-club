{-# LANGUAGE FlexibleInstances #-}

import Data.List

-- b01, b02
length' :: [a] -> Integer
length' [] = 0
length' (_:xs) = 1 + length' xs

-- b03
mean xs = sum xs / fromIntegral (length xs)

-- b04
palindrome xs = []

-- b05
isPalindrome xs = xs == reverse xs

-- b06
sortLists:: Foldable f => [f a] -> [f a]
sortLists = sortOn length

-- b07
intersperse' _ [] = []
intersperse' sep (y:ys) = y ++ [sep] ++ intersperse' sep ys

-- b08
data Tree a = Empty | Node a (Tree a) (Tree a)
height Empty = 0
height (Node _ tree tree') = 1 + max (height tree) (height tree')

-- b09
data Direction = DirLeft | DirRight | Straight
    deriving (Show)

-- b10
type Point = (Double,Double)
instance Num Point where
    (ax,ay) + (bx,by) = (ax+bx,ay+by)
    (ax,ay) - (bx,by) = (ax-bx,ay-by)
    (*) = undefined
    abs = undefined
    signum = undefined
    fromInteger = undefined
-- Use the z of the cross product to compare directions
dir :: Point -> Point -> Point -> Direction
dir a b c =
    case compare (x1*y2) (y1*x2) of
        EQ -> Straight
        -- Right hand rule - positive Z => anti-clockwise
        GT -> DirLeft
        LT -> DirRight
    where
        (x1,y1) = b - a
        (x2,y2) = c - b

-- b11
dirs :: [Point] -> [Direction]
dirs pts =
    map dirTuple $ zip3 pts (tail pts) (drop 2 pts)
    where
        dirTuple (a,b,c) = dir a b c

-- b12
convexHull :: [Point] -> [Point]
convexHull pts = tail $ convexHullHelper pts' []
    where
        compareVec (ax,ay) (bx,by) =
            compare (ay,ax) (by,bx)
        -- minimum on (y,x)
        p0 = minimumBy compareVec pts
        sortKey pt
            | pt == p0 = -2
            -- Use cos, as it is more efficient to calculate than the
            -- actual angles.
            -- cos is a decreasing function (between 0 and pi), so negate
            -- the value, in order to sort by increasing angle
            | otherwise = -cosVec (pt - p0)
        -- We add p0 onto the end, so that we don't have to remove
        -- any points that are at the same angle
        pts' = sortOn sortKey pts ++ [p0]

-- Perform convex hull on sorted points
convexHullHelper :: [Point] -> [Point] -> [Point]
convexHullHelper [] stack =
    case dirs stack of
        -- DirRight (or null) means stack is fine
        [] -> stack
        (DirRight:_) -> stack
        _ ->
            let s:s':ss = stack
            in
                convexHullHelper [] (s:ss)
convexHullHelper (pt:pts) stack =
    case dirs stack of
        -- DirRight (or null) means stack is fine
        [] -> convexHullHelper pts (pt:stack)
        (DirRight:_) -> convexHullHelper pts (pt:stack)
        _ ->
            let s:s':ss = stack
            in
                convexHullHelper (pt:pts) (s:ss)

-- cos of the angle of a vector
cosVec (x,y) =
    x / sqrt ((x**2) + (y**2))

main = do
    putStrLn "hi"
