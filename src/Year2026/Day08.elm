module Year2026.Day08 exposing (Input1, Input2, Output1, Output2, compute1, compute2, input_, main, parse1, parse2, revTriangle, tests1, tests2, triangle)

import Advent
  exposing
    ( Test
      -- , unsafeToInt
      -- , unsafeMaybe
    )



-- 1. TYPES (what is the best representation of the problem?)


type alias Input1 =
  { seed : String
  , start : Int
  , length : Int
  }


type alias Input2 =
  Input1


type alias Output1 =
  String


type alias Output2 =
  String



-- 2. PARSE (mangle the input string into the representation we decided on)


parse1 : String -> Input1
parse1 string =
  let
    nth n line =
      line
        |> String.split " "
        |> List.drop n
        |> List.head
        |> Advent.unsafeMaybe "parse1 nth"
  in
  case String.lines string of
    [ seedLine, startLine, lengthLine ] ->
      { seed = nth 1 seedLine
      , start = nth 2 startLine |> Advent.unsafeToInt
      , length = nth 2 lengthLine |> Advent.unsafeToInt
      }

    _ ->
      Debug.todo "parse1 I PROTEST"


parse2 : String -> Input2
parse2 string =
  parse1 string



-- 3. COMPUTE (actually solve the problem)


compute1 : Input1 -> Output1
compute1 input =
  reallyCompute input


compute2 : Input2 -> Output2
compute2 input =
  let
    realInput =
      { input | start = input.start + 100000000000000 }
  in
  reallyCompute realInput


reallyCompute : Input1 -> Output1
reallyCompute input =
  List.range (input.start - 1) (input.start + input.length - 2)
    |> List.map (charAt input.seed (String.length input.seed))
    |> String.fromList


charAt : String -> Int -> Int -> Char
charAt seed seedLen n =
  if n < seedLen then
    seed
      |> String.dropLeft n
      |> String.uncons
      |> Advent.unsafeMaybe "uncons"
      |> Tuple.first

  else
    let
      x =
        n - seedLen + 1

      batch =
        revTriangle x

      startOfBatch =
        triangle (batch - 1) + 1

      positionInBatch =
        x - startOfBatch

      fromEnd =
        batch - positionInBatch - 1

      index =
        batch - 1 + fromEnd
    in
    charAt seed seedLen index


triangle : Int -> Int
triangle n =
  if n < 0 then
    -1

  else
    (toFloat n * toFloat (n + 1) / 2)
      |> round


{-|

     triangle 5 = 15
     revTriangle 14 = 5
     revTriangle 15 = 5
     revTriangle 16 = 6

-}
revTriangle : Int -> Int
revTriangle n =
  -- Quadratic:
  -- T(steps) = steps(steps+1)/2 = n
  -- -> steps^2 + steps = 2n
  -- -> steps^2 + steps - 2n = 0
  if n < 0 then
    0

  else
    let
      ( a, b, c ) =
        ( 1, 1, -2 * toFloat n )

      quadraticRoot =
        (-b + sqrt (b * b - 4 * a * c)) / 2 / a
    in
    ceiling quadraticRoot



-- 4. TESTS (uh-oh, is this problem a hard one?)


exampleTest : String -> Int -> Int -> String -> Test Input1 Output1
exampleTest name start length expected =
  Test name
    ("Seed: abcde\nPassword start: "
      ++ String.fromInt start
      ++ "\nPassword length: "
      ++ String.fromInt length
    )
    Nothing
    expected


tests1 : List (Test Input1 Output1)
tests1 =
  [ Test "example"
      ("""
Seed: abcde
Password start: 60
Password length: 8
"""
        |> Advent.removeNewlinesAtEnds
      )
      Nothing
      "dceacbed"

  -- just the part appended in each step (boundaries of T(n))
  , exampleTest "appended in step 6" 21 6 "cdebca"
  , exampleTest "appended in step 7" 27 7 "accdebc"
  , exampleTest "appended in step 8" 34 8 "deaccdeb"
  , exampleTest "appended in step 9" 42 9 "bedeaccde"
  , exampleTest "appended in step 10" 51 10 "acbedeaccd"
  , exampleTest "appended in step 11" 61 11 "ceacbedeacc"
  ]


tests2 : List (Test Input2 Output2)
tests2 =
  [ Test "example"
      ("""
Seed: abcde
Password start: 60
Password length: 8
"""
        |> Advent.removeNewlinesAtEnds
      )
      Nothing
      "edebcaac"
  ]



-- BOILERPLATE (shouldn't have to touch this)


input_ : String
input_ =
  """
Seed: thbdfwsv
Password start: 1458
Password length: 16
"""
    |> Advent.removeNewlinesAtEnds


main : Program () ( Output1, Output2 ) Never
main =
  Advent.program
    { input = input_
    , parse1 = parse1
    , parse2 = parse2
    , compute1 = compute1
    , compute2 = compute2
    , tests1 = tests1
    , tests2 = tests2
    }
