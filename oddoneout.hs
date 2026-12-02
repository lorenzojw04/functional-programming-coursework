import Data.List (sort, nub)

-- This is a helper function for generating primes

-- This function checks if a positive integer is a prime number (taken from lectures!)
prime :: Int -> Bool
prime n
    = factors n == [1, n]
    where
        factors n = [ f | f <- [1..n], n `mod` f == 0 ]


-- Question 4.1: A generator

-- This generator generates all 3 digit made up of odd digits
-- that are prime when read forwards but not when read backwards
generator4 :: [String]
generator4 = 
    [ [d1, d2, d3]

    -- this part picks three odd digits from '1' to '9'
    | d1 <- ['1', '3', '5', '7', '9']
    , d2 <- ['1', '3', '5', '7', '9']
    , d3 <- ['1', '3', '5', '7', '9']

    -- this part forms the 3 digit number string
    , let n = [d1, d2, d3]

    -- this part checks that the number is prime forwards but not backwards
    , prime (read n)
    , not (prime (read (reverse n)))
    ]


-- Question 4.2: A selector

-- This selector validates whether a given number N can be substituted into a 3x3
-- grid to create Martha's grid where exactly seven of the eight numbers are reversible primes
selector4 :: String -> Bool
selector4 n = 
    let
        -- this part generates all 3 digit numbers of odd digits that are prime forwards and backwards
        revPrimes = 
            [ [d1, d2, d3] 
            | d1 <- ['1', '3', '5', '7', '9']
            , d2 <- ['1', '3', '5', '7', '9']
            , d3 <- ['1', '3', '5', '7', '9']
            , let numStr = [d1, d2, d3]
            , prime (read numStr)
            , prime (read (reverse numStr))
            ]

        -- this part extracts all eight 3 digit numbers (rows, columns, diagonals) from a 3x3 grid
        getNumbers [g1, g2, g3, g4, g5, g6, g7, g8, g9] = 
            [ [g1, g2, g3], [g4, g5, g6], [g7, g8, g9]
            , [g1, g4, g7], [g2, g5, g8], [g3, g6, g9]
            , [g1, g5, g9], [g3, g5, g7]
            ]
        getNumbers _ = []

        -- this part checks if a grid forms eight different primes that can be reversed
        isGeorge grid = 
            let nums = getNumbers grid
            in length (nub nums) == 8 && all (`elem` revPrimes) nums

        -- this part finds all valid George grids
        georgeGrids = 
            [ r1 ++ r2 ++ r3 
            | r1 <- revPrimes
            , r2 <- revPrimes
            , r3 <- revPrimes
            , isGeorge (r1 ++ r2 ++ r3)
            ]

        -- this part finds all valid Martha grids created by changing 1 digit in a George grid
        marthaGrids = 
            [ mGrid
            | gGrid <- georgeGrids
            , idx <- [0..8]
            , newDigit <- ['1', '3', '5', '7', '9']
            , newDigit /= gGrid !! idx
            , let mGrid = take idx gGrid ++ [newDigit] ++ drop (idx + 1) gGrid
            , let mNums = getNumbers mGrid
            , length (nub mNums) == 8
            , all (prime . read) mNums
            , length [s | s <- mNums, not (prime (read (reverse s)))] == 1
            ]

        -- this part extracts the odd one out prime number from each valid Martha grid
        oddOnesOut = 
            [ s
            | m <- marthaGrids
            , s <- getNumbers m
            , not (prime (read (reverse s)))
            ]

    -- this part checks if the input number N is one of the valid odd one out solutions
    in n `elem` oddOnesOut


-- Question 4.3: A main program

main :: IO ()
main
    = print ( filter selector4 generator4 )