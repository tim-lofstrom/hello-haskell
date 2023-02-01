import Data.Function

harmonic n = sum $ map (\k -> 1/k) [1 .. n]

harm2 n = sum [1/k | k <- [1..n]]

harm 1 = 1
harm n = 1/n + harm (n - 1)