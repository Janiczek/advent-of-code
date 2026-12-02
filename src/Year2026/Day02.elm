module Year2026.Day02 exposing (Input1, Input2, Output1, Output2, compute1, compute2, input_, main, parse1, parse2, tests1, tests2)

import Advent
  exposing
    ( Test
      -- , unsafeToInt
    , unsafeMaybe
    )
import Dict exposing (Dict)
import Dict.Extra
import List.Extra



-- 1. TYPES (what is the best representation of the problem?)


type Color
  = R
  | O
  | Y
  | G
  | B
  | V


type alias Input1 =
  List Color


type alias Input2 =
  List Color


type alias Output1 =
  Int


type alias Output2 =
  Int



-- 2. PARSE (mangle the input string into the representation we decided on)


parse1 : String -> Input1
parse1 string =
  string
    |> String.toList
    |> List.filterMap toColor


toColor : Char -> Maybe Color
toColor char =
  case char of
    'r' ->
      Just R

    'o' ->
      Just O

    'y' ->
      Just Y

    'g' ->
      Just G

    'b' ->
      Just B

    'v' ->
      Just V

    _ ->
      Nothing


parse2 : String -> Input2
parse2 string =
  parse1 string



-- 3. COMPUTE (actually solve the problem)


colorToIndex : Color -> Int
colorToIndex c =
  case c of
    R ->
      0

    O ->
      1

    Y ->
      2

    G ->
      3

    B ->
      4

    V ->
      5


compute1 : Input1 -> Output1
compute1 input =
  input
    |> walk1 0 R


walk1 : Int -> Color -> List Color -> Int
walk1 accDistance currentColor colors =
  case colors of
    [] ->
      accDistance

    nextColor :: rest ->
      walk1
        (accDistance + walkedDistance currentColor nextColor)
        nextColor
        rest


walkedDistance : Color -> Color -> Int
walkedDistance c1 c2 =
  let
    i1 =
      colorToIndex c1

    i2 =
      colorToIndex c2

    diff =
      i2 - i1

    wrapped =
      diff |> modBy 6
  in
  if wrapped == 0 then
    6

  else
    wrapped


indexToColor : Int -> Color
indexToColor i =
  case i |> modBy 6 of
    0 ->
      R

    1 ->
      O

    2 ->
      Y

    3 ->
      G

    4 ->
      B

    5 ->
      V

    _ ->
      Debug.todo "impossible"


compute2 : Input2 -> Output2
compute2 input =
  let
    counter : Dict {- Color -} Int Int
    counter =
      input
        |> List.map colorToIndex
        |> Dict.Extra.frequencies
  in
  walk2 0 R counter


previous : Color -> Color
previous c =
  case c of
    R ->
      V

    V ->
      B

    B ->
      G

    G ->
      Y

    Y ->
      O

    O ->
      R


iterate : Int -> a -> (a -> a) -> List a
iterate n init fn =
  let
    go : Int -> a -> List a -> List a
    go todo current acc =
      if todo <= 0 then
        acc

      else
        go
          (todo - 1)
          (fn current)
          (current :: acc)
  in
  go n init []
    |> List.reverse


preferences : Color -> List Color
preferences c =
  c :: iterate 5 (previous c) previous


walk2 : Int -> Color -> Dict Int Int -> Int
walk2 accDistance currentColor colors =
  if Dict.isEmpty colors then
    accDistance

  else
    let
      worstColor : Color
      worstColor =
        preferences currentColor
          |> List.Extra.find
              (\c -> Dict.member (colorToIndex c) colors)
          |> unsafeMaybe "always a pref available"
    in
    let
      newColors : Dict Int Int
      newColors =
        colors
          |> Dict.update (colorToIndex worstColor)
              (\maybeN ->
                case maybeN of
                  Nothing ->
                    let
                      _ =
                        Debug.log "??? no color to dec"
                    in
                    Nothing

                  Just n ->
                    if n == 1 then
                      Nothing

                    else
                      Just (n - 1)
              )
    in
    walk2
      (accDistance + walkedDistance currentColor worstColor)
      worstColor
      newColors



-- 4. TESTS (uh-oh, is this problem a hard one?)


tests1 : List (Test Input1 Output1)
tests1 =
  [ Test "my own 1" "o" Nothing 1
  , Test "my own 2" "y" Nothing 2
  , Test "example 1" "roygbv" Nothing 11
  , Test "example 2" "vbgyor" Nothing 30
  , Test "example 3" "vvvvvv" Nothing 35
  ]


tests2 : List (Test Input2 Output2)
tests2 =
  [ Test "example 1" "rybryb" Nothing 32
  , Test "example 2" "vrvbvg" Nothing 33
  , Test "example 3" "groovyyoyo" Nothing 55
  , Test "example 4" "roygbvroygbvroygbv" Nothing 103
  ]



-- BOILERPLATE (shouldn't have to touch this)


input_ : String
input_ =
  """
oyoyryrrboorybovvyyrvvovryorvrbovoryovyvrryyyovrrovvryrorborobovoooyvybvrrbvvrrrobvvoooyorvbroyrryoboyvorvoyoyvrrvyroorvrrrovorvrrvrrrrrvbovbrvbyoryorrrorvbyoyvroororrroooobyrbrrobrvrrrrvooorobvrrovrovooryvyoobvvvrvvvyyroovrovrvbvrovbbyrrrorrbbvorbovyoovvbyoyyovrrrrbrvyrvyrvorrvryrorrrrvbrrvoryvrovyooyrvryrorbovrrvbryryoroboyooroooyyryorrvvryvooyovoboyovyryryyybyovrrvovooryyrryoboybvorrvrbbyvoyorovooyrobyrrryyooovvorvbobbryrrvvvorbrbvoorbrooroovboryvoryyyryobybbrrovoyvoryryrryrooooooyyrvvrvrrooovrvvryvyvrvoyorvyrbbbroyoyoooyroyyyoooryrryvryryvybrrrrbovvborvyyyvrvbvyyybyryryoyvvorvooooboorrooorrryvobbboyorrybrorvoyrrvryvoyrorboyryovoyoooorryrovrvvrrvrboobrvrvrvroobybyrryorvybvoyovrybyrroovrovrrovbyoroorvyvooooyrrooyovrrvborooroyyovbrroyvrbvyyvyoryyoovovoybrobryorovroyoorbvbyvyyrryorboyovoovybororrryvovvoryovoororvvryrrobrovyvovryvyovoryrryrvvvvybyrbyvvvybrrrrborororrrvvyvvorrybvvbyoyrrovrvvorvbrorrovrvrvoorovyvbyrbyboybbovorvborroovbryorvrrorrbvovororyrvyroovooyrbyvyrvvyrvryrvoyvoyyyrovvybyyrobrrrvrvyoorrbvrvyobbyvvyoyoyvryorrrororryvoryyoyvvvbvybrrybo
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
