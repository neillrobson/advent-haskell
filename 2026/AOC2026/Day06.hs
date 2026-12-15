module AOC2026.Day06 () where

{-
Start at any corner.
Invariant: you only have two adjacent vertices up for consideration.
From those two vertices' adjacency lists, find the untouched shared vertex.
Add that vertex to some list to find the midpoint of.
Repeat until you hit the opposite corner.
-}
