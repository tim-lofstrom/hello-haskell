{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Redundant bracket" #-}
{-# HLINT ignore "Redundant lambda" #-}

sumSquareOrSquareSum2 x y =
  if sumSquare > squareSum
    then sumSquare
    else squareSum
  where
    sumSquare = x ^ 2 + y ^ 2
    squareSum = (x + y) ^ 2

body2 sumSquare squareSum =
  if sumSquare > squareSum
    then sumSquare
    else squareSum

body =
  ( \sumSquare squareSum ->
      if sumSquare > squareSum
        then sumSquare
        else squareSum
  )

sumSquareOrSquareSum x y = body (x ^ 2 + y ^ 2) ((x + y) ^ 2)

sumSquareOrSquareSum3 x y =
  let sumSquare = x ^ 2 + y ^ 2
      squareSum = (x + y) ^ 2
   in if sumSquare > squareSum
        then sumSquare
        else squareSum