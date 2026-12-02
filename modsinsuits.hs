import Data.List (sort, nub, (\\))

-- These are two helper functions that makes the code a bit simpler 

-- This function calculates a single card's modified value in a 2 card hand
scoreCard :: (Char, Int) -> Int -> Double
scoreCard ('S', v) _      = fromIntegral (v ^ 2)
scoreCard ('H', v) _      = fromIntegral v / 2.0
scoreCard ('C', v) _      = fromIntegral (-v)
scoreCard ('D', v) vOther = fromIntegral v / fromIntegral vOther
scoreCard _ _             = 0.0

-- This function calculates the total score of a 2 card hand
scoreHand :: ((Char, Int), (Char, Int)) -> Double
scoreHand ((s1, v1), (s2, v2))
    | v1 == v2  = 0.0
    | otherwise = scoreCard (s1, v1) v2 + scoreCard (s2, v2) v1


-- Question 3.1: A generator

-- This generator generates all initial with the following conditions:
-- Four different suits and face values must be dealt
-- Jo's score is a positive whole number
-- Bo's score is the negative of Jo's score
generator3 :: [(((Char, Int), (Char, Int)), ((Char, Int), (Char, Int)))]
generator3 = 
    [ (((s1, v1), (s2, v2)), ((s3, v3), (s4, v4)))

    -- this part picks four different card face values from 1 to 13
    | v1 <- [1..13]
    , v2 <- [1..13], v2 /= v1
    , v3 <- [1..13], v3 /= v1, v3 /= v2
    , v4 <- [1..13], v4 /= v1, v4 /= v2, v4 /= v3

    -- this part gives each card a different suit
    , s1 <- ['C', 'D', 'H', 'S']
    , s2 <- ['C', 'D', 'H', 'S'] \\ [s1]
    , s3 <- ['C', 'D', 'H', 'S'] \\ [s1, s2]
    , s4 <- ['C', 'D', 'H', 'S'] \\ [s1, s2, s3]

    -- this part calculates the card values for Jo's hand
    , let joScore = scoreHand ((s1, v1), (s2, v2))

    -- this part calculates the card values for Bo's hand
    , let boScore = scoreHand ((s3, v3), (s4, v4))

    -- this part checks that Jo's score is a positive whole number
    , joScore > 0 && joScore == fromIntegral (round joScore)

    -- this part makes sure that Bo's score is the negative of Jo's score
    , boScore == -joScore
    ]


-- Question 3.2: A selector

-- This selector validates whether both Jo and Bo's scores are the same
-- and that all four different suits are still showing in both hands
-- after they exchange their second cards
selector3 :: (((Char, Int), (Char, Int)), ((Char, Int), (Char, Int))) -> Bool
selector3 (((s1, v1), (s2, v2)), ((s3, v3), (s4, v4))) = 
    let
        -- this part calculates the initial card values for Jo's hand
        joScore = scoreHand ((s1, v1), (s2, v2))

        -- this part calculates the initial card values for Bo's hand
        boScore = scoreHand ((s3, v3), (s4, v4))

        -- this part creates the remaining 48 card deck after removing the dealt out cards
        deck = [(s, v) | s <- ['C', 'D', 'H', 'S'], v <- [1..13]] \\ [(s1, v1), (s2, v2), (s3, v3), (s4, v4)]

        -- this part finds all valid replacement pairs for Jo's and Bo's second cards
        validExchanges = 
            [ ((ns2, nv2), (ns4, nv4))
            | (ns2, nv2) <- deck
            , (ns4, nv4) <- deck, (ns4, nv4) /= (ns2, nv2)

            -- this part calculates Jo's new hand score with the new second card
            , let newJoScore = scoreHand ((s1, v1), (ns2, nv2))

            -- this part calculates Bo's new hand score with the new second card
            , let newBoScore = scoreHand ((s3, v3), (ns4, nv4))

            -- this part checks that scores are the same and four suits are still showing in both hands
            , newJoScore == joScore
            , newBoScore == boScore
            , sort [s1, ns2, s3, ns4] == ['C', 'D', 'H', 'S']
            ]

    -- this part verifies Jo's initial positive whole score and Bo's negative score,
    -- and makes sure that at least one valid card exchange exists
    in sort [s1, s2, s3, s4] == "CDHS"
    && length (nub [v1, v2, v3, v4]) == 4
    && joScore > 0 
    && joScore == fromIntegral (round joScore) 
    && boScore == -joScore 
    && not (null validExchanges)


-- Question 3.3: A main program

main :: IO ()
main
    = print ( filter selector3 generator3 )