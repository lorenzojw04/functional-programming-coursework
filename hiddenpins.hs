import Data.List (sort, (\\))

-- Question 2.1: A generator

-- This generator generates pairs of 4 digit numbers 
generator2 :: [(String, String)]
generator2 = 
    [ ([c1, c2, c3, c4], [t1, t2, t3, t4])

    -- this part is the card PIN section. The conditions ensure that
    -- everything is in decreasing order
    | c1 <- ['0'..'9']
    , c2 <- ['0'..'9'], c1 > c2
    , c3 <- ['0'..'9'], c2 > c3
    , c4 <- ['0'..'9'], c3 > c4

    -- this part is the telephone PIN section which makes sure that
    -- the card PIN digits so that no digits overlap between the two PINs
    , t1 <- ['1'..'9'] \\ [c1, c2, c3, c4]
    , t2 <- ['0'..'9'] \\ [c1, c2, c3, c4]
    , t3 <- ['0'..'9'] \\ [c1, c2, c3, c4]
    , t4 <- ['0'..'9'] \\ [c1, c2, c3, c4]
    ]


-- Question 2.2: A selector

-- This selector validates whether squaring the last two digits of the card
-- PIN number is the same as the telephone PIN number
selector2 :: (String, String) -> Bool
selector2 (c, t) = 
    let
        -- this part removes the first 2 digits of the card PIN
        lastTwo = drop 2 c
        
        -- this part just converts the strings to integers
        rootVal = read lastTwo :: Int
        phoneVal = read t :: Int
        
    -- this part verifies that squaring the last 2 digits of card PIN gives us the telephone PIN value
    in rootVal ^ 2 == phoneVal


-- Question 2.3: A main program

main :: IO ()
main 
    = print (filter selector2 generator2)