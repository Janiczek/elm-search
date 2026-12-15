module SearchTests exposing (suite)

import Dict exposing (Dict)
import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer)
import Search exposing (..)
import Set exposing (Set)
import Test exposing (Test)


suite : Test
suite =
  Test.describe "Search"
    [ readmeExamples
    , onAllTypes stackSafety
    , floodFill
    , allShortestPaths
    , dijkstraShortestPath
    , aStarShortestPath
    ]


readmeExamples : Test
readmeExamples =
  Test.describe "Examples from README.md"
    [ Test.test "Shortest number of steps" <|
        \() ->
          Search.search
            { initTodos = [ { n = 1, steps = 0 } ]
            , initState = Set.empty
            , type_ = Search.BreadthFirst
            , process =
                \seen { n, steps } ->
                  if n == 20 then
                    Return seen steps

                  else
                    Continue
                      { newState = Set.insert n seen
                      , addedTodos =
                          [ { n = n * 2, steps = steps + 1 }
                          , { n = n + 3, steps = steps + 1 }
                          ]
                      }
            , prune = Just (\seen { n } -> n > 20 || Set.member n seen)
            }
            |> Expect.equal
                ( Set.fromList [ 1, 2, 4, 5, 7, 8, 10, 11, 14, 16 ]
                , Just 4
                )
    , Test.test "Shortest path" <|
        \() ->
          Search.search
            { initTodos = [ { n = 1, path = [] } ]
            , initState = Set.empty
            , type_ = Search.BreadthFirst
            , process =
                \seen { n, path } ->
                  let
                    newPath =
                      n :: path
                  in
                  if n == 20 then
                    Return seen (List.reverse newPath)

                  else
                    Continue
                      { newState = Set.insert n seen
                      , addedTodos =
                          [ { n = n * 2, path = newPath }
                          , { n = n + 3, path = newPath }
                          ]
                      }
            , prune = Just (\seen { n } -> n > 20 || Set.member n seen)
            }
            |> Expect.equal
                ( Set.fromList [ 1, 2, 4, 5, 7, 8, 10, 11, 14, 16 ]
                , Just [ 1, 2, 5, 10, 20 ]
                )
    , Test.test "Finding all paths" <|
        \() ->
          Search.search
            { initTodos = [ { n = 1, path = [] } ]
            , initState = []
            , type_ = Search.BreadthFirst
            , process =
                \paths { n, path } ->
                  let
                    newPath =
                      n :: path
                  in
                  if n == 20 then
                    Continue
                      { newState = List.reverse newPath :: paths
                      , addedTodos = []
                      }

                  else
                    Continue
                      { newState = paths
                      , addedTodos =
                          [ { n = n * 2, path = newPath }
                          , { n = n + 3, path = newPath }
                          ]
                      }
            , prune = Just (\_ { n } -> n > 20)
            }
            |> Expect.equal
                ( [ [ 1, 2, 5, 8, 11, 14, 17, 20 ]
                  , [ 1, 2, 4, 8, 11, 14, 17, 20 ]
                  , [ 1, 4, 8, 11, 14, 17, 20 ]
                  , [ 1, 2, 4, 7, 14, 17, 20 ]
                  , [ 1, 4, 7, 14, 17, 20 ]
                  , [ 1, 2, 4, 7, 10, 20 ]
                  , [ 1, 4, 7, 10, 20 ]
                  , [ 1, 2, 5, 10, 20 ]
                  ]
                , Nothing
                )
    , Test.test "Finding a solution at specific depth" <|
        \() ->
          Search.search
            { initTodos = [ { n = 1, path = [] } ]
            , initState = ()
            , type_ = Search.DepthFirst
            , process =
                \() { n, path } ->
                  let
                    newPath =
                      n :: path
                  in
                  if n == 34 && List.length path == 6 then
                    Return () (List.reverse newPath)

                  else
                    Continue
                      { newState = ()
                      , addedTodos =
                          [ { n = n * 2, path = newPath }
                          , { n = n + 3, path = newPath }
                          ]
                      }
            , prune = Just (\_ { n, path } -> n > 34 || List.length path > 6)
            }
            |> Expect.equal ( (), Just [ 1, 2, 4, 7, 14, 17, 34 ] )
    , Test.test "Budget" <|
        \() ->
          Search.search
            { initTodos = [ 1 ]
            , initState = 10
            , type_ = Search.BreadthFirst
            , process =
                \budget n ->
                  if budget <= 0 then
                    Stop budget

                  else if modBy 3 n == 0 then
                    Return (budget - 1) n

                  else
                    Continue
                      { newState = budget - 1
                      , addedTodos = [ n * 2, n + 3 ]
                      }
            , prune = Nothing
            }
            |> Expect.equal ( 0, Nothing )
    ]


onAllTypes : (String -> Search.Type Float -> Test) -> Test
onAllTypes toTest =
  Test.concat
    [ toTest " (BFS)" BreadthFirst
    , toTest " (DFS)" DepthFirst
    , toTest " (best-first)" (BestFirst identity)
    ]


stackSafety : String -> Search.Type Float -> Test
stackSafety labelSuffix searchType =
  Test.test ("Stack safety" ++ labelSuffix) <|
    \() ->
      Search.search
        { initTodos = [ 12000 ] -- Node usually hits the recursion limit below 11k
        , initState = 0
        , type_ = searchType
        , process =
            \count k ->
              if k == 0 then
                Return count "done"

              else
                Continue
                  { newState = count + 1
                  , addedTodos = [ k - 1 ]
                  }
        , prune = Nothing
        }
        |> Expect.equal ( 12000, Just "done" )


floodFill : Test
floodFill =
  let
    walls : Set ( Int, Int )
    walls =
      {-
         ..#....
         ..#.##.
         ###.#..
         ....#.#
      -}
      Set.fromList [ ( 2, 0 ), ( 2, 1 ), ( 4, 1 ), ( 5, 1 ), ( 0, 2 ), ( 1, 2 ), ( 2, 2 ), ( 4, 2 ), ( 4, 3 ), ( 6, 3 ) ]

    toTest : ( Int, Int ) -> List ( Int, Int ) -> Test
    toTest initXY expected =
      Test.test ("Flood fill - " ++ Debug.toString initXY) <|
        \() ->
          Search.search
            { initTodos = [ initXY ]
            , initState = Set.empty
            , type_ = Search.BreadthFirst
            , process =
                \filled (( x, y ) as xy) ->
                  Continue
                    { newState = Set.insert xy filled
                    , addedTodos =
                        [ ( x - 1, y )
                        , ( x + 1, y )
                        , ( x, y - 1 )
                        , ( x, y + 1 )
                        ]
                    }
            , prune =
                Just
                  (\filled (( x, y ) as xy) ->
                    Set.member xy walls
                      || Set.member xy filled
                      || (x < 0)
                      || (y < 0)
                      || (x > 6)
                      || (y > 3)
                  )
            }
            |> Expect.equal ( Set.fromList expected, Nothing )
  in
  Test.describe "Flood fill"
    [ toTest ( 0, 0 ) [ ( 0, 0 ), ( 1, 0 ), ( 0, 1 ), ( 1, 1 ) ]
    , toTest ( 1, 0 ) [ ( 0, 0 ), ( 1, 0 ), ( 0, 1 ), ( 1, 1 ) ]
    , toTest ( 2, 0 ) []
    , toTest ( 3, 0 ) [ ( 0, 3 ), ( 1, 3 ), ( 2, 3 ), ( 3, 3 ), ( 3, 2 ), ( 3, 1 ), ( 3, 0 ), ( 4, 0 ), ( 5, 0 ), ( 6, 0 ), ( 6, 1 ), ( 6, 2 ), ( 5, 2 ), ( 5, 3 ) ]
    ]


shortestPath =
  { walls =
      {-
         .##....
         ....##.
         ###.#..
         ###...#
      -}
      Set.fromList [ ( 1, 0 ), ( 2, 0 ), ( 4, 1 ), ( 5, 1 ), ( 0, 2 ), ( 1, 2 ), ( 2, 2 ), ( 4, 2 ), ( 0, 3 ), ( 1, 3 ), ( 2, 3 ), ( 6, 3 ) ]
  , start = ( 0, 0 )
  , goal = ( 4, 3 )
  , minX = 0
  , maxX = 6
  , minY = 0
  , maxY = 3
  , expectedPath =
      -- takes 7 steps (the other path takes 13)
      [ ( 0, 0 ), ( 0, 1 ), ( 1, 1 ), ( 2, 1 ), ( 3, 1 ), ( 3, 2 ), ( 3, 3 ), ( 4, 3 ) ]
  }


allShortestPaths : Test
allShortestPaths =
  Test.test "All shortest paths" <|
    \() ->
      let
        ( bestPaths, _ ) =
          Search.search
            { initTodos = [ ( shortestPath.start, [ shortestPath.start ] ) ]
            , initState = Dict.singleton shortestPath.start [ shortestPath.start ]
            , type_ = Search.BreadthFirst
            , process =
                \bestPath ( ( x, y ) as xy, path ) ->
                  Continue
                    { newState = Dict.insert xy path bestPath
                    , addedTodos =
                        [ ( x - 1, y ), ( x + 1, y ), ( x, y - 1 ), ( x, y + 1 ) ]
                          |> List.map (\nxy -> ( nxy, nxy :: path ))
                    }
            , prune =
                Just
                  (\bestPath ( ( x, y ) as xy, path ) ->
                    (x < shortestPath.minX)
                      || (y < shortestPath.minY)
                      || (x > shortestPath.maxX)
                      || (y > shortestPath.maxY)
                      || Set.member xy shortestPath.walls
                      || (case Dict.get xy bestPath of
                            Nothing ->
                              False

                            Just bestPath_ ->
                              List.length bestPath_ < List.length path
                         )
                  )
            }
      in
      Dict.get shortestPath.goal bestPaths
        |> Maybe.map List.reverse
        |> Expect.equal (Just shortestPath.expectedPath)


dijkstraShortestPath : Test
dijkstraShortestPath =
  Test.test "Dijkstra shortest path" <|
    \() ->
      Search.search
        { initTodos =
            [ { node = shortestPath.start
              , cost = 0
              , path = [ shortestPath.start ]
              }
            ]
        , initState = Set.empty
        , type_ = Search.BestFirst .cost -- Similar to A* below but the heuristic is 0. Dijkstra is a degenerate version of A*!
        , process =
            \seen { node, cost, path } ->
              if node == shortestPath.goal then
                Return seen (List.reverse path)

              else
                let
                  ( x, y ) =
                    node
                in
                Continue
                  { newState = Set.insert node seen
                  , addedTodos =
                      [ ( x - 1, y ), ( x + 1, y ), ( x, y - 1 ), ( x, y + 1 ) ]
                        |> List.map
                            (\nxy ->
                              { node = nxy
                              , cost = cost + 1
                              , path = nxy :: path
                              }
                            )
                  }
        , prune =
            Just
              (\seen { node } ->
                let
                  ( x, y ) =
                    node
                in
                (x < shortestPath.minX)
                  || (y < shortestPath.minY)
                  || (x > shortestPath.maxX)
                  || (y > shortestPath.maxY)
                  || Set.member node shortestPath.walls
                  || Set.member node seen
              )
        }
        |> Expect.equal
            ( Set.fromList [ ( 0, 0 ), ( 0, 1 ), ( 1, 1 ), ( 2, 1 ), {- wrong guess -} ( 3, 0 ), ( 3, 1 ), ( 3, 2 ), ( 3, 3 ), {- wrong guess -} ( 4, 0 ) ]
            , Just shortestPath.expectedPath
            )


aStarShortestPath : Test
aStarShortestPath =
  Test.test "A* shortest path" <|
    \() ->
      let
        -- This needs to never overestimate the actual cost and be consistent.
        -- Manhattan distance works for orthogonal moves in this example.
        heuristicToGoal : ( Int, Int ) -> Float
        heuristicToGoal xy =
          toFloat (manhattanDistance shortestPath.goal xy)

        manhattanDistance : ( Int, Int ) -> ( Int, Int ) -> Int
        manhattanDistance ( x1, y1 ) ( x2, y2 ) =
          abs (x1 - x2) + abs (y1 - y2)
      in
      Search.search
        { initTodos =
            [ { node = shortestPath.start
              , cost = 0
              , path = [ shortestPath.start ]
              }
            ]
        , initState = Set.empty
        , type_ = Search.BestFirst (\{ node, cost } -> cost + heuristicToGoal node)
        , process =
            \seen { node, cost, path } ->
              if node == shortestPath.goal then
                Return seen (List.reverse path)

              else
                let
                  ( x, y ) =
                    node
                in
                Continue
                  { newState = Set.insert node seen
                  , addedTodos =
                      [ ( x - 1, y ), ( x + 1, y ), ( x, y - 1 ), ( x, y + 1 ) ]
                        |> List.map
                            (\nxy ->
                              { node = nxy
                              , cost = cost + 1
                              , path = nxy :: path
                              }
                            )
                  }
        , prune =
            Just
              (\seen { node } ->
                let
                  ( x, y ) =
                    node
                in
                (x < shortestPath.minX)
                  || (y < shortestPath.minY)
                  || (x > shortestPath.maxX)
                  || (y > shortestPath.maxY)
                  || Set.member node shortestPath.walls
                  || Set.member node seen
              )
        }
        |> Expect.equal
            ( Set.fromList [ ( 0, 0 ), ( 0, 1 ), ( 1, 1 ), ( 2, 1 ), ( 3, 1 ), ( 3, 2 ), ( 3, 3 ) ]
            , Just shortestPath.expectedPath
            )
