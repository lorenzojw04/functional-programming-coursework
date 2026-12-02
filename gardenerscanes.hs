import Data.List (sort)


-- Question 1.1: A generator

-- This generator generates all possible combinations of four broken can pieces that fit the conditions
generator1 :: [(Int, Int, Int, Int)]
-- this part is the actual generator, it generates each of the possible side lengths
generator1 
    = [(a, 98 - a, c, 98 - c) | a <- [1..49], c <- [1..49]]


-- Question 1.2: A selector

-- This selector validates whether the tuples satisfy all the rules of the problem
-- It uses Heron's formula to calculate the area from side lengths and checks everything is correct
selector1 :: (Int, Int, Int, Int) -> Bool
selector1 (a, b, c, d) = 
    let sorted = sort [a, b, c, d]

        -- this part sorts the four pieces from smallest to largest to make things easier
        p1 = sorted !! 0
        p2 = sorted !! 1
        p3 = sorted !! 2
        p4 = sorted !! 3
        
        -- first triangle (first and largest pieces)
        side1A = 70.0
        side1B = fromIntegral p1
        side1C = fromIntegral p4

        -- second triangle (two middle pieces)
        side2A = 70.0
        side2B = fromIntegral p2
        side2C = fromIntegral p3

        -- this part here calculates the semi perimeters needed for Heron's formula
        s1 = (side1A + side1B + side1C) / 2.0
        s2 = (side2A + side2B + side2C) / 2.0

        -- this part does the calculation for everything inside the square root of Heron's formula
        inside1 = s1 * (s1 - side1A) * (s1 - side1B) * (s1 - side1C)
        inside2 = s2 * (s2 - side2A) * (s2 - side2B) * (s2 - side2C)

        -- this part makes sure that the triangles are valid (making sure that in sqrt(x), x > 0)
        validTriangle1 = inside1 > 0
        validTriangle2 = inside2 > 0

        -- this part calculates the actual areas
        area1 = sqrt inside1
        area2 = sqrt inside2

        -- this part checks to see if the areas are whole numbers of square inches
        validWhole1 = area1 == fromIntegral (round area1)
        validWhole2 = area2 == fromIntegral (round area2)

        -- this part checks to see if the two areas are 504 square inches apart from each other
        difference = abs (round area1 - round area2)
    
    in a + b == 98 && c + d == 98
    && validTriangle1 && validTriangle2 && validWhole1 && validWhole2 && difference == 504

-- Question 1.3: A main program

main :: IO ()
main
    = print ( filter selector1 generator1 )