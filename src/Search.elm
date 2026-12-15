module Search exposing
  ( Step(..)
  , Type(..)
  , search
  )

-- TODO priority queue variant
-- TODO see the whole list of todos at once in process()?

import Queue exposing (Queue)


type Step todo state returnValue
  = Return state returnValue
  | Continue
      { newState : state
      , addedTodos : List todo
      }
  | Stop state


type Type
  = DepthFirst
  | BreadthFirst


search :
  { initTodos : List todo
  , initState : state
  , type_ : Type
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
