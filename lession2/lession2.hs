x = 1

calcChange owed given =
    if change > 0
        then change
        else test
    where
        change = given - owed
        test = 1


inc x y = x + y

double x = x * 2

square x = x * x

minusOneOrElse n =
    if odd n
        then n - 2
        else 3 * n + 1