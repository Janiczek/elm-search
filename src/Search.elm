module Search exposing
  ( search
  , Type(..)
  , Step(..)
  )

{-|

@docs search
@docs Type
@docs Step

-}

-- TODO priority queue variant
-- TODO see the whole list of todos at once in process()?

import MinPriorityQueue exposing (MinPriorityQueue)
import Queue exposing (Queue)


{-| Outcome of processing a single Todo.

**Return** stops the search with a return value.

**Stop** stops the search without a return value.

**Continue** updates the state and adds new Todos to process.

-}
type Step todo state returnValue
  = Return state returnValue
  | Stop state
  | Continue
      { newState : state
      , addedTodos : List todo
      }


{-| **DepthFirst** search adds Todos to the front of the list (so the first of them
immediately gets processed):

    [1,2,3] -> (process 1) Continue [99,100] -> [99,100,2,3]

**BreadthFirst** search adds Todos to the back of the queue (so they only get
processed after all previously added Todos get processed):

    [1,2,3] -> (process 1) Continue [99,100] -> [2,3,99,100]

**BestFirst** search uses a heuristic: it will pick up the Todos with for which it gives the smallest Float:

    -- assuming a heuristic preferring evens over odds and small numbers over large ones:
    [1,2,3] -> [2,1,3] -> (process 2) Continue [99,100] -> [100,1,3,99]

-}
type Type todo
  = DepthFirst
  | BreadthFirst
  | BestFirst (todo -> Float)


{-| Start a search.

**type\_** determines whether this search will be Breadth-first or Depth-first.
See [`Type`](#Type).

**process** is the function that looks at a specific Todo and determines what
happens next. See [`Step`](#Step).

**prune** can optionally skip each Todo based on the current State and contents
of the Todo. Returning True here skips the considered Todo. (Note: when you
don't use state at all in the prune predicate, it can be more efficient to not
add such Todos at all when `Continue`ing.)

**The return value** is the final returned State and, optionally, the return value
given in the `Return` Step.

For examples see [`README.md`](/) or the test suite.

-}
search :
  { initTodos : List todo
  , initState : state
  , type_ : Type todo
  , process : state -> todo -> Step todo state returnValue
  , prune : Maybe (state -> todo -> Bool)
  }
  -> ( state, Maybe returnValue )
search r =
  let
    prune =
      case r.prune of
        Nothing ->
          \_ _ -> False

        Just pruneFn ->
          pruneFn
  in
  case r.type_ of
    BreadthFirst ->
      breadthFirst r.process prune r.initState (Queue.fromList r.initTodos)

    DepthFirst ->
      depthFirst r.process prune r.initState r.initTodos

    BestFirst toPriority ->
      bestFirst toPriority r.process prune r.initState (MinPriorityQueue.fromList toPriority r.initTodos)


{-| Stack, `addedTodos ++ rest`, we can use a List
-}
depthFirst :
  (state -> todo -> Step todo state returnValue)
  -> (state -> todo -> Bool)
  -> state
  -> List todo
  -> ( state, Maybe returnValue )
depthFirst process prune state todos =
  case todos of
    [] ->
      ( state, Nothing )

    todo :: rest ->
      if prune state todo then
        depthFirst process prune state rest

      else
        case process state todo of
          Return newState returnValue ->
            ( newState, Just returnValue )

          Stop newState ->
            ( newState, Nothing )

          Continue new ->
            depthFirst
              process
              prune
              new.newState
              (new.addedTodos ++ rest)


{-| Queue, idealistically `rest ++ addedTodos`, would be inefficient so let's use a real queue
-}
breadthFirst :
  (state -> todo -> Step todo state returnValue)
  -> (state -> todo -> Bool)
  -> state
  -> Queue todo
  -> ( state, Maybe returnValue )
breadthFirst process prune state todos =
  let
    ( maybeTodo, rest ) =
      Queue.dequeue todos
  in
  case maybeTodo of
    Nothing ->
      ( state, Nothing )

    Just todo ->
      if prune state todo then
        breadthFirst process prune state rest

      else
        case process state todo of
          Return newState returnValue ->
            ( newState, Just returnValue )

          Stop newState ->
            ( newState, Nothing )

          Continue new ->
            breadthFirst
              process
              prune
              new.newState
              (List.foldl Queue.enqueue rest new.addedTodos)


{-| Priority queue, picks the item with the min priority next.
-}
bestFirst :
  (todo -> Float)
  -> (state -> todo -> Step todo state returnValue)
  -> (state -> todo -> Bool)
  -> state
  -> MinPriorityQueue todo
  -> ( state, Maybe returnValue )
bestFirst toPriority process prune state todos =
  case MinPriorityQueue.dequeue todos of
    Nothing ->
      ( state, Nothing )

    Just ( todo, rest ) ->
      if prune state todo then
        bestFirst toPriority process prune state rest

      else
        case process state todo of
          Return newState returnValue ->
            ( newState, Just returnValue )

          Stop newState ->
            ( newState, Nothing )

          Continue new ->
            bestFirst
              toPriority
              process
              prune
              new.newState
              (List.foldl (MinPriorityQueue.enqueue toPriority) rest new.addedTodos)
