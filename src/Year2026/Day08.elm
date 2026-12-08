module Year2026.Day08 exposing (Input1, Input2, Output1, Output2, compute1, compute2, input_, main, parse1, parse2, tests1, tests2)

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
  let
    neededLength_ : Int
    neededLength_ =
      neededLength input

    longEnoughString : String
    longEnoughString =
      growPassword 1 neededLength_ input.seed
  in
  longEnoughString
    |> String.slice (input.start - 1) neededLength_


growPassword : Int -> Int -> String -> String
growPassword len neededLen seed =
  let
    _ =
      Debug.log "grow password" ( len, seed )
  in
  if String.length seed >= neededLen then
    seed

  else
    let
      pos =
        len - 1

      addition =
        seed
          |> String.slice pos (pos + len)
          |> Debug.log "taken"
          |> String.reverse
          |> Debug.log "addition"

      newSeed =
        seed ++ addition
    in
    growPassword (len + 1) neededLen newSeed


neededLength : Input1 -> Int
neededLength i =
  -- 60, 8 -> 67
  -- 1, 8 -> 8
  i.start + i.length - 1


compute2 : Input2 -> Output2
compute2 input =
  let
    realInput =
      { input | start = input.start + 1000000000000 }

    supposedLengthNeeded =
      neededLength realInput
        |> Debug.log "supposed length needed"

    itersNeeded =
      revTriangle supposedLengthNeeded
        |> Debug.log "iters needed"

    lengthNeeded =
      (itersNeeded * 2)
        |> Debug.log "length needed"
  in
  "yyy"


revTriangle : Int -> Int
revTriangle n =
  -- TODO assuming +/- doesn't matter
  -- T(steps) = steps(steps+1)/2 = n
  -- -> steps^2 + steps = 2n
  -- -> steps^2 + steps - 2n = 0
  let
    ( a, b, c ) =
      ( 1, 1, -2 * toFloat n )
  in
  -- sqrt (1 - 8 * c) / 2 - 1
  round (-b + sqrt (b * b - 4 * a * c) / 2 / a)



-- 4. TESTS (uh-oh, is this problem a hard one?)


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
