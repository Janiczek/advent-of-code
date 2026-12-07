module Advent exposing
    ( Test
    , digitCharToInt
    , doNTimes
    , doUntil
    , logGrid
    , pairings
    , program
    , removeNewlinesAtEnds
    , solveLinearEquations
    , unsafeHead
    , unsafeMaybe
    , unsafeResult
    , unsafeToInt
    )

import Dict exposing (Dict)
import Grid exposing (Grid)
import List.Cartesian
import List.Extra


program :
    { input : String
    , parse1 : String -> input1
    , parse2 : String -> input2
    , compute1 : input1 -> output1
    , compute2 : input2 -> output2
    , tests1 : List (Test input1 output1)
    , tests2 : List (Test input2 output2)
    }
    -> Program () ( output1, output2 ) Never
program { input, parse1, parse2, compute1, compute2, tests1, tests2 } =
    Platform.worker
        { init =
            \_ ->
                let
                    testResults1 =
                        tests1
                            |> List.reverse
                            |> List.map
                                (\test ->
                                    let
                                        _ =
                                            Debug.log "[START]" ()
                                    in
                                    runTest "*" parse1 compute1 test
                                        |> Debug.log "[END]"
                                )
                in
                let
                    testResults2 =
                        tests2
                            |> List.reverse
                            |> List.map
                                (\test ->
                                    let
                                        _ =
                                            Debug.log "[START]" ()
                                    in
                                    runTest "**" parse2 compute2 test
                                        |> Debug.log "[END]"
                                )
                in
                let
                    announce _ _ =
                        Debug.log "Tests passed!" ()

                    _ =
                        announce testResults1 testResults2
                in
                let
                    _ =
                        Debug.log "Running part 1 on real input" ()
                in
                let
                    output1 =
                        input
                            |> Debug.log "[START]"
                            |> parse1
                            |> compute1
                            |> Debug.log "[END]"
                            |> Debug.log "Output 1"
                in
                let
                    _ =
                        Debug.log "Running part 2 on real input" ()
                in
                let
                    output2 =
                        input
                            |> Debug.log "[START]"
                            |> parse2
                            |> compute2
                            |> Debug.log "[END]"
                            |> Debug.log "Output 2"
                in
                ( ( output1, output2 )
                , Cmd.none
                )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


type alias Test input output =
    { description : String
    , input : String
    , expectedParsedInput : Maybe input
    , expectedOutput : output
    }


runTest : String -> (String -> input) -> (input -> output) -> Test input output -> ()
runTest puzzleType parse compute { description, input, expectedParsedInput, expectedOutput } =
    let
        _ =
            Debug.log
                ("Running test " ++ puzzleType)
                description
    in
    let
        parsedInput =
            parse input

        output =
            compute parsedInput
    in
    if
        (expectedParsedInput /= Nothing)
            && (expectedParsedInput /= Just parsedInput)
    then
        Debug.todo <|
            "\nTest \""
                ++ description
                ++ "\" for "
                ++ puzzleType
                ++ " failed on `parse`:\n  input:    "
                ++ Debug.toString input
                ++ "\n  expected: "
                ++ Debug.toString (unsafeMaybe "test - expected parsed input" expectedParsedInput)
                ++ "\n  actual:   "
                ++ Debug.toString parsedInput
                ++ "\n"

    else if output /= expectedOutput then
        Debug.todo <|
            "\nTest \""
                ++ description
                ++ "\" for "
                ++ puzzleType
                ++ " failed on `compute`:\n  input:    "
                ++ Debug.toString parsedInput
                ++ "\n  expected: "
                ++ Debug.toString expectedOutput
                ++ "\n  actual:   "
                ++ Debug.toString output
                ++ "\n"

    else
        ()


unsafeToInt : String -> Int
unsafeToInt string =
    string
        |> String.toInt
        |> Result.fromMaybe "Whatever"
        |> Result.mapError (\_ -> Debug.todo "Wrong input to unsafeToInt!")
        |> Result.withDefault 0


unsafeHead : List a -> a
unsafeHead list =
    case list of
        x :: _ ->
            x

        _ ->
            Debug.todo "Wrong input to unsafeHead!"


digitCharToInt : Char -> Int
digitCharToInt char =
    -- 48 == Char.toCode '0'
    -- Char.toCode '5' - 48 == 5
    Char.toCode char - 48


unsafeMaybe : String -> Maybe a -> a
unsafeMaybe location maybe =
    case maybe of
        Just x ->
            x

        Nothing ->
            Debug.todo location


unsafeResult : String -> Result err a -> a
unsafeResult location result =
    case result of
        Ok x ->
            x

        Err err ->
            Debug.todo ("[" ++ location ++ "]: " ++ Debug.toString err ++ "\n\n\n")


removeNewlinesAtEnds : String -> String
removeNewlinesAtEnds string =
    if String.startsWith "\n" string then
        removeNewlinesAtEnds (String.dropLeft 1 string)

    else if String.endsWith "\n" string then
        removeNewlinesAtEnds (String.dropRight 1 string)

    else
        string


pairings : List a -> List ( a, a )
pairings xs =
    case xs of
        [] ->
            []

        x :: xs_ ->
            List.map (\y -> ( x, y )) xs_ ++ pairings xs_


doNTimes : Int -> (a -> a) -> a -> a
doNTimes n fn value =
    if n <= 0 then
        value

    else
        doNTimes (n - 1) fn (fn value)


doWhile : (a -> a -> Bool) -> (a -> a) -> a -> a
doWhile pred fn value =
    let
        newValue =
            fn value
    in
    if pred value newValue then
        doWhile pred fn newValue

    else
        newValue


doUntil : (a -> a -> Bool) -> (a -> a) -> a -> a
doUntil pred fn value =
    doWhile (\old new -> not <| pred old new) fn value


logGrid : String -> Grid Int -> Grid Int
logGrid label grid =
    let
        dict : Dict ( Int, Int ) Int
        dict =
            Grid.toDict grid

        allPositions : List ( Int, Int )
        allPositions =
            Dict.keys dict

        xs_ : List Int
        xs_ =
            List.map Tuple.first allPositions

        ys_ : List Int
        ys_ =
            List.map Tuple.second allPositions

        minX : Int
        minX =
            xs_
                |> List.minimum
                |> unsafeMaybe "minX"

        maxX : Int
        maxX =
            xs_
                |> List.maximum
                |> unsafeMaybe "maxX"

        minY : Int
        minY =
            ys_
                |> List.minimum
                |> unsafeMaybe "minY"

        maxY : Int
        maxY =
            ys_
                |> List.maximum
                |> unsafeMaybe "maxY"

        data =
            List.Cartesian.map2
                (\x y ->
                    ( ( x, y )
                    , Dict.get ( x, y ) dict
                        |> Maybe.map String.fromInt
                        |> Maybe.withDefault "."
                    )
                )
                (List.range minX maxX)
                (List.range minY maxY)
                |> List.Extra.groupWhile (\( ( x1, _ ), _ ) ( ( x2, _ ), _ ) -> x1 == x2)
                |> List.map (\( x, xs ) -> x :: xs)
                |> List.Extra.transpose
                |> List.map (List.map Tuple.second >> String.concat)
                |> String.join "\n"

        _ =
            Debug.log (data ++ "\n            ") label
    in
    grid


{-| Solve a linear system.
This should work with rectangular matrices, redundant rules, unachored variables.

     2x + y = 5
      x - y = 1

     A = [[2, 1]
         ,[1, -1]
         ]
     b = [5, 1]
     -->
     Just [Just 2, Just 1] --> x = 2, y = 1


     x = 5
     x = 1

     A = [[1]
         ,[1]
         ]
     b = [5, 1]
     -->
     Nothing --> inconsistent (contradictory)


     x = 5
     (missing equation for y)

     A = [[1,0]
         ]
     b = [5]
     -->
     Just [Just 5, Nothing] --> x = 5, y is undetermined

-}
solveLinearEquations : List (List Float) -> List Float -> Maybe (List (Maybe Float))
solveLinearEquations a b =
    let
        eps =
            1.0e-9

        numRows =
            List.length a

        numCols =
            List.head a
                |> unsafeMaybe "empty matrix"
                |> List.length

        forwardAndBackwardElimination :
            Int
            -> Dict Int Int
            -> Int
            -> List (List Float)
            -> List Float
            ->
                { pivotRow : Int
                , pivots : Dict Int Int
                , a : List (List Float)
                , b : List Float
                }
        forwardAndBackwardElimination pivotRow pivots col accA accB =
            if col >= numCols || pivotRow >= numRows then
                { pivotRow = pivotRow
                , pivots = pivots
                , a = accA
                , b = accB
                }

            else
                let
                    -- partial pivoting - find row >= pivotRow with largest |A[r][col]|
                    bestR : Int
                    bestR =
                        List.range pivotRow (numRows - 1)
                            |> List.Extra.maximumBy (\r -> abs (getAt2 accA r col))
                            |> unsafeMaybe "best R"
                in
                -- if whole column was 0, this variable is unanchored
                if abs (getAt2 accA bestR col) < eps then
                    forwardAndBackwardElimination
                        pivotRow
                        pivots
                        (col + 1)
                        accA
                        accB

                else
                    let
                        -- swap bestR and pivotRow
                        swappedA =
                            List.Extra.swapAt pivotRow bestR accA

                        swappedB =
                            List.Extra.swapAt pivotRow bestR accB

                        -- normalize pivotRow so A[pivotRow][col] is 1.0
                        pivotVal =
                            getAt2 swappedA pivotRow col

                        normalizedA =
                            List.foldl
                                (\c foldA -> updateAt2 foldA pivotRow c (\v -> v / pivotVal))
                                swappedA
                                (List.range col (numCols - 1))

                        normalizedB =
                            updateAt swappedB pivotRow (\v -> v / pivotVal)

                        -- eliminate the column in all other rows (above and below)
                        ( eliminatedA, eliminatedB ) =
                            List.foldl
                                (\r ( foldA, foldB ) ->
                                    let
                                        factor =
                                            getAt2 foldA r col
                                    in
                                    if r /= pivotRow && abs factor > eps then
                                        ( List.foldl
                                            (\c innerFoldA ->
                                                updateAt2
                                                    innerFoldA
                                                    r
                                                    c
                                                    (\v -> v - factor * getAt2 innerFoldA pivotRow c)
                                            )
                                            foldA
                                            (List.range col (numCols - 1))
                                        , updateAt
                                            foldB
                                            r
                                            (\v -> v - factor * getAt foldB pivotRow)
                                        )

                                    else
                                        ( foldA, foldB )
                                )
                                ( normalizedA, normalizedB )
                                (List.range 0 (numRows - 1))
                    in
                    forwardAndBackwardElimination
                        (pivotRow + 1)
                        (Dict.insert col pivotRow pivots)
                        (col + 1)
                        eliminatedA
                        eliminatedB

        eliminated =
            forwardAndBackwardElimination 0 Dict.empty 0 a b
    in
    -- Check for contradictory rules
    if
        List.any
            (\r -> abs (getAt eliminated.b r) > eps)
            (List.range eliminated.pivotRow (numRows - 1))
    then
        Nothing

    else
        -- Extract solutions (Nothing for unanchored variables)
        Dict.foldl
            (\col r acc ->
                let
                    hasFreeVars =
                        List.any
                            (\c -> abs (getAt2 eliminated.a r c) > eps)
                            (List.range (col + 1) (numCols - 1))
                in
                if hasFreeVars then
                    acc

                else
                    List.Extra.setAt col (Just (getAt eliminated.b r)) acc
            )
            (List.repeat numCols Nothing)
            eliminated.pivots
            |> Just


getAt : List Float -> Int -> Float
getAt a i =
    a
        |> List.Extra.getAt i
        |> unsafeMaybe ("getAt: i " ++ Debug.toString i)


getAt2 : List (List Float) -> Int -> Int -> Float
getAt2 a i j =
    a
        |> List.Extra.getAt i
        |> unsafeMaybe ("getAt2: i " ++ Debug.toString i)
        |> List.Extra.getAt j
        |> unsafeMaybe ("getAt2: j " ++ Debug.toString j)


setAt : List Float -> Int -> Float -> List Float
setAt a i v =
    a
        |> List.Extra.setAt i v


setAt2 : List (List Float) -> Int -> Int -> Float -> List (List Float)
setAt2 a i j v =
    a
        |> List.Extra.updateAt i
            (\inner ->
                inner
                    |> List.Extra.setAt j v
            )


updateAt : List Float -> Int -> (Float -> Float) -> List Float
updateAt a i fn =
    a
        |> List.Extra.updateAt i fn


updateAt2 : List (List Float) -> Int -> Int -> (Float -> Float) -> List (List Float)
updateAt2 a i j fn =
    a
        |> List.Extra.updateAt i
            (\inner ->
                inner
                    |> List.Extra.updateAt j fn
            )
