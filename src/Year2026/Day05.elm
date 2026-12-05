module Year2026.Day05 exposing (Input1, Input2, Output1, Output2, compute1, compute2, input_, main, parse1, parse2, tests1, tests2, toOct)

import Advent
  exposing
    ( Test
      -- , unsafeToInt
      -- , unsafeMaybe
    )
import RadixInt
import Set exposing (Set)



-- 1. TYPES (what is the best representation of the problem?)


type alias Input1 =
  List Op


type alias Input2 =
  List Op


type alias Output1 =
  Int


type alias Output2 =
  Int



-- 2. PARSE (mangle the input string into the representation we decided on)


type Op
  = Append Int
  | MulBy Int
  | DivBy Int
  | Replace Int Int
  | ToOct
  | Bksp


parse1 : String -> Input1
parse1 string =
  {-
     [ Append 9
     , MulBy 9
     , DivBy 2
     , Replace 1 9
     , ToOct
     , Bksp
     ]
  -}
  [ Append 1
  , MulBy 6
  , Append 8
  , Replace 0 5
  , DivBy 3
  , ToOct
  , Bksp
  , Replace 1 9
  , MulBy 7
  ]


parse2 : String -> Input2
parse2 string =
  parse1 string



-- 3. COMPUTE (actually solve the problem)


eval : Op -> Int -> Int
eval op acc =
  let
    attempt =
      eval_ op acc
  in
  if attempt > 9999 then
    acc

  else
    attempt


eval_ : Op -> Int -> Int
eval_ op acc =
  case op of
    Append a ->
      acc * 10 + a

    MulBy a ->
      acc * a

    DivBy a ->
      acc // a

    Replace a b ->
      acc
        |> String.fromInt
        |> String.replace
            (String.fromInt a)
            (String.fromInt b)
        |> Advent.unsafeToInt

    ToOct ->
      toOct acc

    Bksp ->
      acc // 10


toOct : Int -> Int
toOct acc =
  acc
    |> RadixInt.fromInt (RadixInt.Base 8)
    |> RadixInt.toList
    |> List.reverse
    |> List.map String.fromInt
    |> String.concat
    |> Advent.unsafeToInt


evalMany : Int -> List Op -> Int
evalMany acc ops =
  List.foldl eval acc ops


compute1 : Input1 -> Output1
compute1 input =
  input
    |> allCombinationsOfUpToPresses 3
    |> List.map (evalMany 0)
    |> Set.fromList
    |> Set.toList
    |> List.sum


allCombinationsOfUpToPresses : Int -> List Op -> List (List Op)
allCombinationsOfUpToPresses n keys =
  if n <= 0 then
    []

  else if n == 1 then
    keys
      |> List.map List.singleton

  else
    let
      previous =
        allCombinationsOfUpToPresses (n - 1) keys
    in
    -- ??
    previous
      |> List.concatMap
          (\comb ->
            keys |> List.map (\k -> k :: comb)
          )


compute2 : Input2 -> Output2
compute2 keys =
  let
    go : Set Int -> List Int -> Set Int
    go seen todos =
      case todos of
        [] ->
          seen

        todo :: rest ->
          let
            newNumbers =
              keys
                |> List.filterMap
                    (\k ->
                      let
                        new =
                          eval k todo
                      in
                      if Set.member new seen then
                        Nothing

                      else
                        Just new
                    )
          in
          go
            (List.foldl Set.insert seen newNumbers)
            (newNumbers ++ rest)
  in
  go Set.empty [ 0 ]
    |> Set.toList
    |> List.sum



-- 4. TESTS (uh-oh, is this problem a hard one?)


tests1 : List (Test Input1 Output1)
tests1 =
  [{- Test "example"
      "input"
      Nothing -- Just "parsed-input"
      -1
   -}
  ]


tests2 : List (Test Input2 Output2)
tests2 =
  []



-- BOILERPLATE (shouldn't have to touch this)


input_ : String
input_ =
  """
[1] [*6] [8] [0->5] [/3] [oct] [bksp] [1->9] [*7]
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
