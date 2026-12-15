# elm-search

A library for breadth-first search (BFS) and depth-first search (DFS).

Uses the ["List of TODOs" pattern](https://martin.janiczek.cz/2023/06/27/fp-pattern-list-of-todos.html) from my blog.

DFS is usually great for searches for any solution (or any at a given depth),
while BFS is nice for finding shortest paths.

The library can be used for both exhaustive and early-returning searches.

## Examples

### Shortest number of steps (BFS, early return)

Let's find the shortest number of steps from 1 to 20, using only `n * 2` and `n + 3` operations.

```elm
import Search
import Set exposing (Set)

type alias Todo = 
    { n : Int 
    , steps : Int 
    }
type alias State = Set Int -- Seen (processed) numbers

Search.search
    { initTodos = [ { n = 1, steps = 0 } ]
    , initState = Set.empty
    , type_ = Search.BreadthFirst -- Finding the best path usually needs BFS.
                                  -- In this problem it also lets us stop early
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
    , prune = Just (\seen {n} -> n > 20 || Set.member n seen)
    }
-->
( Set.fromList [1,2,4,5,7,8,10,11,14,16] -- numbers we explored
, Just 4 -- we can get there in 4 steps!
)
```

### Shortest path (BFS, early return)

We found we can get from 1 to 20 in 4 steps, but we don't know which steps...

Second try: let's also remember the paths so we know _how_ to do that.

```elm
import Search
import Set exposing (Set)

type alias Todo = 
    { n : Int 
    , path : List Int -- The change: instead of counting the numbers on tha path, let's remember them
    }
type alias State = Set Int -- Still the seen numbers 
    
Search.search
    { initTodos = [ { n = 1, path = [] } ]
    , initState = Set.empty
    , type_ = Search.BreadthFirst
    , process = 
        \seen { n, path } -> 
            let newPath = n :: path in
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
    , prune = Just (\seen {n} -> n > 20 || Set.member n seen)
    }
-->
( Set.fromList [1,2,4,5,7,8,10,11,14,16]
, Just [1,2,5,10,20] -- now we know!
)
```

### Finding all paths (BFS, exhaustive)

What if we want to know _all_ of possible paths from 1 to 20?

```elm
import Search

type alias Todo = { n : Int, path : List Int }
type alias State = List (List Int) -- Paths 1->20 we found so far

Search.search
    { initTodos = [ { n = 1, path = [] } ]
    , initState = []
    , type_ = Search.BreadthFirst -- For "find all possibilities" Depth vs Breadth usually doesn't matter
    , process = 
        \paths { n, path } -> 
            let newPath = n :: path in
            if n == 20 then
                -- Remember the found path, but continue with other Todos
                Continue
                    { newState = (List.reverse newPath) :: paths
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
    , prune = Just (\_ {n} -> n > 20)
    }
--> 
( [ [1,2,5,8,11,14,17,20]
  , [1,2,4,8,11,14,17,20]
  , [1,4,8,11,14,17,20]
  , [1,2,4,7,14,17,20]
  , [1,4,7,14,17,20]
  , [1,2,4,7,10,20]
  , [1,4,7,10,20]
  , [1,2,5,10,20]
  ]
, Nothing -- we didn't use Return -> we went through all Todos
)
```

### Finding a solution at specific depth (DFS, early return)

A bit contrived example to show off when DFS is more preferable to BFS.

Let's try to find (any) sequence of exactly 6 operations that lands on the number 34.

```elm
import Search

type alias Todo = { n : Int, path : List Int }
type alias State = () -- We don't need any state here

Search.search
    { initTodos = [ { n = 1, path = [] } ]
    , initState = ()
    , type_ = Search.DepthFirst
    , process = 
        \() { n, path } -> 
            let newPath = n :: path in
            if n == 34 && List.length path == 6 then
                -- We found it!
                Return () (List.reverse newPath)

            else
                Continue
                    { newState = ()
                    , addedTodos =
                        [ { n = n * 2, path = newPath }
                        , { n = n + 3, path = newPath }
                        ]
                    }
    , prune = Just (\_ {n, path} -> n > 34 || List.length path > 6)
    }
 -->
( () -- we held no state
, Just [1,2,4,7,14,17,34]
)
```

Aside: Pruning is applied when popping a Todo off of the current Todos. If your
prune condition is purely Todo-based like above (doesn't read State at all), it
can be more performant to prune before adding the new Todos (filter the list of
`addedTodos` before giving it to `Continue`).

### Search with a budget (BFS, stopping)

Depending on the problem, search can run for a long time (or even forever).

The `Search.Step` type has a `Stop state` constructor allowing for the use of a
budget (or giving up the search for any other reason, eg. seeing a State or a
Todo that makes it clear the search won't be successful).

Let's try to find a reachable multiple of 3. (We won't be successful.) We'll set a budget of 10 Todos to process.

```elm
import Search

type alias Todo = Int -- our current number
type alias State = Int -- budget

Search.search
    { initTodos = [ 1 ]
    , initState = 10
    , type_ = Search.BreadthFirst
    , process = 
        \budget n -> 
            if budget <= 0 then 
                -- Let's stop the search
                Stop budget

            else if modBy 3 n == 0 then
                -- We found a multiple of 3!
                Return (budget - 1) n

            else
                Continue 
                    { newState = budget - 1
                    , addedTodos = [ n * 2 , n + 3 ]
                    }
    , prune = Nothing
    }
--> 
( 0 -- no remaining budget
, Nothing -- we didn't find the multiple
)
```

If you add `let _ = Debug.log "budget" budget in` inside `process`, you'll be able to see:

```
budget: 10
budget: 9
budget: 8
budget: 7
budget: 6
budget: 5
budget: 4
budget: 3
budget: 2
budget: 1
budget: 0
```

irregarless of the Todos seen by each step. (It wouldn't have worked in the intended way if
you put the budget inside the Todos themselves.)

## No-AI declaration

Everything in this repo (code, prose) is fully human-writen.
