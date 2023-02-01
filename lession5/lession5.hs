{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

-- {-# HLINT ignore "Redundant lambda" #-}
-- {-# HLINT ignore "Redundant bracket" #-}
-- {-# HLINT ignore "Avoid lambda using `infix`" #-}
-- {-# HLINT ignore "Avoid lambda" #-}

ifEven f x =
  if even x
    then f x
    else x

genIfXEven x f = ifEven f x

getRequestURL host apiKey resource id =
  host
    ++ "/"
    ++ resource
    ++ "/"
    ++ id
    ++ "?token="
    ++ apiKey

genHostRequestBuilder host apiKey resource id = getRequestURL host apiKey resource id


genApiRequestBuilder hostBuilder apiKey resource id =
                                                     hostBuilder apiKey
                                                     resource id

exampleUrlBuilder = genHostRequestBuilder "http://example.com"

myExampleUrlBuilder = genApiRequestBuilder exampleUrlBuilder "1337hAsk3ll"


add4 a b c d = a + b + c + d

addXto3 x b c d =
              add4 x b c d

addXYto2 x y c d =
                 add4 x y c d

mystery = add4 3

anotherMystery = add4 2 3
