module Grid exposing
  ( Dir(..)
  , Grid
  , Neighbours(..)
  , addPosition
  , all
  , allNeighbourPositions
  , allNeighbours
  , allNeighboursOrDefault
  , allNeighboursWithPositions
  , allPositions
  , at
  , atOrDefault
  , defaultFn
  , deltaToDir
  , diagonalNeighbourPositions
  , diagonalNeighbours
  , diagonalNeighboursOrDefault
  , diagonalNeighboursWithPositions
  , dirToDelta
  , filter
  , from2DList
  , from2DListWithOrigin
  , fromDict
  , fromList
    -- TODO , fromString
  , getByDeltas
  , getByDeltasOrDefault
  , init
  , map
  , mapPositions
  , member
  , orthogonalNeighbourPositions
  , orthogonalNeighbours
  , orthogonalNeighboursOrDefault
  , orthogonalNeighboursWithDirections
  , orthogonalNeighboursWithPositions
  , pathToDirs
  , print
  , set
  , shortestPath
  , size
  , toDict
  , toList
  )

import AStar
import Dict exposing (Dict)
import Dict.Extra
import List.Cartesian
import List.Extra
import Set exposing (Set)


type Grid a
  = Grid
      { default : ( Int, Int ) -> a
      , dict : Dict ( Int, Int ) a
      }


type Neighbours
  = AllNeighbours
  | DiagonalNeighbours
  | OrthogonalNeighbours


type Dir
  = Left
  | Right
  | Up
  | Down
  | UpLeft
  | UpRight
  | DownLeft
  | DownRight


init : (( Int, Int ) -> a) -> Grid a
init default =
  Grid
    { default = default
    , dict = Dict.empty
    }


defaultFn : Grid a -> (( Int, Int ) -> a)
defaultFn (Grid g) =
  g.default


fromList : (( Int, Int ) -> a) -> List ( ( Int, Int ), a ) -> Grid a
fromList default list =
  fromDict default (Dict.fromList list)


fromDict : (( Int, Int ) -> a) -> Dict ( Int, Int ) a -> Grid a
fromDict default dict =
  Grid
    { default = default
    , dict = dict
    }


from2DList : (( Int, Int ) -> a) -> List (List a) -> Grid a
from2DList default list2D =
  from2DListWithOrigin default ( 0, 0 ) list2D


from2DListWithOrigin : (( Int, Int ) -> a) -> ( Int, Int ) -> List (List a) -> Grid a
from2DListWithOrigin default ( ox, oy ) list2D =
  list2D
    |> List.indexedMap
        (\y row ->
          row
            |> List.indexedMap (\x cell -> ( ( ox + x, oy + y ), cell ))
        )
    |> List.concat
    |> fromList default


toList : Grid a -> List ( ( Int, Int ), a )
toList (Grid g) =
  Dict.toList g.dict


toDict : Grid a -> Dict ( Int, Int ) a
toDict (Grid g) =
  g.dict


allPositions : Grid a -> List ( Int, Int )
allPositions (Grid g) =
  Dict.keys g.dict


at : ( Int, Int ) -> Grid a -> Maybe a
at pos (Grid g) =
  Dict.get pos g.dict


atOrDefault : ( Int, Int ) -> Grid a -> a
atOrDefault pos ((Grid g) as g_) =
  at pos g_
    |> Maybe.withDefault (g.default pos)


set : ( Int, Int ) -> a -> Grid a -> Grid a
set pos val (Grid g) =
  Grid { g | dict = Dict.insert pos val g.dict }


map : (( Int, Int ) -> a -> b) -> Grid a -> Grid b
map fn (Grid g) =
  Grid
    { default = \xy -> fn xy (g.default xy)
    , dict = Dict.map fn g.dict
    }


mapPositions : List ( Int, Int ) -> (( Int, Int ) -> a -> a) -> Grid a -> Grid a
mapPositions positions fn (Grid g) =
  Grid
    { g | dict = List.foldl (\pos d -> Dict.update pos (Maybe.map (fn pos)) d) g.dict positions }


filter : (( Int, Int ) -> a -> Bool) -> Grid a -> Grid a
filter fn (Grid g) =
  Grid { g | dict = Dict.filter fn g.dict }


getByDeltasOrDefault : List ( Int, Int ) -> ( Int, Int ) -> Grid a -> List a
getByDeltasOrDefault deltas pos grid =
  deltas
    |> List.map (\delta -> atOrDefault (addPosition pos delta) grid)


getByDeltas : List ( Int, Int ) -> ( Int, Int ) -> Grid a -> List a
getByDeltas deltas pos grid =
  deltas
    |> List.filterMap (\delta -> at (addPosition pos delta) grid)


allNeighboursOrDefault : ( Int, Int ) -> Grid a -> List a
allNeighboursOrDefault =
  getByDeltasOrDefault allNeighbours_


diagonalNeighboursOrDefault : ( Int, Int ) -> Grid a -> List a
diagonalNeighboursOrDefault =
  getByDeltasOrDefault diagonalNeighbours_


orthogonalNeighboursOrDefault : ( Int, Int ) -> Grid a -> List a
orthogonalNeighboursOrDefault =
  getByDeltasOrDefault orthogonalNeighbours_


allNeighbours : ( Int, Int ) -> Grid a -> List a
allNeighbours =
  getByDeltas allNeighbours_


allNeighboursWithPositions : ( Int, Int ) -> Grid a -> List ( ( Int, Int ), a )
allNeighboursWithPositions position grid =
  allNeighbours_
    |> List.filterMap
        (\delta ->
          let
            newPosition =
              addPosition position delta
          in
          at newPosition grid
            |> Maybe.map (Tuple.pair newPosition)
        )


diagonalNeighbours : ( Int, Int ) -> Grid a -> List a
diagonalNeighbours =
  getByDeltas diagonalNeighbours_


diagonalNeighboursWithPositions : ( Int, Int ) -> Grid a -> List ( ( Int, Int ), a )
diagonalNeighboursWithPositions position grid =
  diagonalNeighbours_
    |> List.filterMap
        (\delta ->
          let
            newPosition =
              addPosition position delta
          in
          at newPosition grid
            |> Maybe.map (Tuple.pair newPosition)
        )


orthogonalNeighbours : ( Int, Int ) -> Grid a -> List a
orthogonalNeighbours =
  getByDeltas orthogonalNeighbours_


orthogonalNeighboursWithPositions : ( Int, Int ) -> Grid a -> List ( ( Int, Int ), a )
orthogonalNeighboursWithPositions position grid =
  orthogonalNeighbours_
    |> List.filterMap
        (\delta ->
          let
            newPosition =
              addPosition position delta
          in
          at newPosition grid
            |> Maybe.map (Tuple.pair newPosition)
        )


orthogonalNeighboursWithDirections : ( Int, Int ) -> Grid a -> List ( Dir, a )
orthogonalNeighboursWithDirections ( x, y ) grid =
  orthogonalNeighboursWithPositions ( x, y ) grid
    |> List.map
        (\( ( nx, ny ), obj ) ->
          let
            delta =
              ( nx - x, ny - y )
          in
          case Dict.get delta deltaToDir of
            Nothing ->
              Debug.todo "o.neighbours - delta to dir?"

            Just dir ->
              ( dir, obj )
        )


allNeighbourPositions : ( Int, Int ) -> List ( Int, Int )
allNeighbourPositions pos =
  List.map (addPosition pos) allNeighbours_


diagonalNeighbourPositions : ( Int, Int ) -> List ( Int, Int )
diagonalNeighbourPositions pos =
  List.map (addPosition pos) diagonalNeighbours_


orthogonalNeighbourPositions : ( Int, Int ) -> List ( Int, Int )
orthogonalNeighbourPositions pos =
  List.map (addPosition pos) orthogonalNeighbours_


addPosition : ( Int, Int ) -> ( Int, Int ) -> ( Int, Int )
addPosition ( dx, dy ) ( x, y ) =
  ( x + dx, y + dy )


allNeighbours_ : List ( Int, Int )
allNeighbours_ =
  [ ( -1, -1 ), ( 0, -1 ), ( 1, -1 ), ( -1, 0 ), ( 1, 0 ), ( -1, 1 ), ( 0, 1 ), ( 1, 1 ) ]


diagonalNeighbours_ : List ( Int, Int )
diagonalNeighbours_ =
  [ ( -1, -1 ), ( 1, -1 ), ( -1, 1 ), ( 1, 1 ) ]


orthogonalNeighbours_ : List ( Int, Int )
orthogonalNeighbours_ =
  [ ( 0, -1 ), ( -1, 0 ), ( 1, 0 ), ( 0, 1 ) ]


all : (( Int, Int ) -> a -> Bool) -> Grid a -> Bool
all pred (Grid g) =
  dictAll pred g.dict


dictAll : (comparable -> val -> Bool) -> Dict comparable val -> Bool
dictAll pred dict =
  not <| Dict.Extra.any (\pos v -> not <| pred pos v) dict


member : ( Int, Int ) -> Grid a -> Bool
member pos (Grid g) =
  Dict.member pos g.dict


shortestPath :
  Neighbours
  -> (( Int, Int ) -> ( Int, Int ) -> a -> Bool)
  -> ( Int, Int )
  -> ( Int, Int )
  -> Grid a
  -> Maybe (List ( Int, Int ))
shortestPath ns isOkMove from to grid =
  let
    nsFunction =
      case ns of
        AllNeighbours ->
          allNeighboursWithPositions

        OrthogonalNeighbours ->
          orthogonalNeighboursWithPositions

        DiagonalNeighbours ->
          diagonalNeighboursWithPositions

    movesFrom : ( Int, Int ) -> Set ( Int, Int )
    movesFrom from_ =
      grid
        |> nsFunction from_
        |> List.filterMap
            (\( to_, obj ) ->
              if isOkMove from_ to_ obj then
                Just to_

              else
                Nothing
            )
        |> Set.fromList
  in
  AStar.findPath
    AStar.straightLineCost
    movesFrom
    from
    to


deltaToDir : Dict ( Int, Int ) Dir
deltaToDir =
  [ Right
  , Left
  , Up
  , Down
  , UpLeft
  , DownLeft
  , UpRight
  , DownRight
  ]
    |> List.map (\dir -> ( dirToDelta dir, dir ))
    |> Dict.fromList


pathToDirs : List ( Int, Int ) -> List Dir
pathToDirs path =
  path
    |> List.Extra.groupsOfWithStep 2 1
    |> List.map
        (\group ->
          case group of
            [ ( x1, y1 ), ( x2, y2 ) ] ->
              case Dict.get ( x2 - x1, y2 - y1 ) deltaToDir of
                Nothing ->
                  Debug.todo "pathToDirs: Unexpected XY diff"

                Just dir ->
                  dir

            _ ->
              Debug.todo "unexpected group (not a pair)"
        )


print : (a -> Char) -> Grid a -> String
print objToChar grid =
  let
    dict =
      toDict grid

    { minX, maxX, minY, maxY } =
      size grid
  in
  List.Cartesian.map2
    (\x y ->
      ( ( x, y )
      , Dict.get ( x, y ) dict
          |> Maybe.map (objToChar >> String.fromChar)
          |> Maybe.withDefault " "
      )
    )
    (List.range minX maxX)
    (List.range minY maxY)
    |> List.Extra.groupWhile
        (\( ( x1, _ ), _ ) ( ( x2, _ ), _ ) ->
          x1 == x2
        )
    |> List.map (\( x, xs ) -> x :: xs)
    |> List.Extra.transpose
    |> List.map (List.map Tuple.second >> String.concat)
    |> String.join "\n"


dirToDelta : Dir -> ( Int, Int )
dirToDelta dir =
  case dir of
    Right ->
      ( 1, 0 )

    Left ->
      ( -1, 0 )

    Up ->
      ( 0, -1 )

    Down ->
      ( 0, 1 )

    UpLeft ->
      ( -1, -1 )

    DownLeft ->
      ( -1, 1 )

    UpRight ->
      ( 1, -1 )

    DownRight ->
      ( 1, 1 )


size :
  Grid a
  ->
    { width : Int
    , height : Int
    , minX : Int
    , maxX : Int
    , minY : Int
    , maxY : Int
    }
size grid =
  let
    dict : Dict ( Int, Int ) a
    dict =
      toDict grid

    allPos : List ( Int, Int )
    allPos =
      Dict.keys dict

    xs_ : List Int
    xs_ =
      List.map Tuple.first allPos

    ys_ : List Int
    ys_ =
      List.map Tuple.second allPos

    minX : Int
    minX =
      case List.minimum xs_ of
        Nothing ->
          Debug.todo "minX"

        Just min ->
          min

    maxX : Int
    maxX =
      case List.maximum xs_ of
        Nothing ->
          Debug.todo "maxX"

        Just max ->
          max

    minY : Int
    minY =
      case List.minimum ys_ of
        Nothing ->
          Debug.todo "minY"

        Just min ->
          min

    maxY : Int
    maxY =
      case List.maximum ys_ of
        Nothing ->
          Debug.todo "maxY"

        Just max ->
          max

    width : Int
    width =
      maxX - minX + 1

    height : Int
    height =
      maxY - minY + 1
  in
  { minX = minX
  , maxX = maxX
  , minY = minY
  , maxY = maxY
  , width = width
  , height = height
  }
