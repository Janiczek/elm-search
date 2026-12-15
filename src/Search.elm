module Search exposing
  ( Outcome(..)
  , Step(..)
  , Type(..)
  , search
  )

-- TODO priority queue variant
-- TODO actually just a queue for BFS would also be nice
-- TODO see the whole list of todos at once in process()?


type Step todo state result
  = Return state result
  | Continue
      { newState : state
      , addedTodos : List todo
      }
  | Stop state


type Outcome state result
  = Found state result
  | NotFound state


type Type
  = DepthFirst
  | BreadthFirst


search :
  { initTodos : List todo
  , initState : state
  , type_ : Type
  , process : state -> todo -> Step todo state result
  , prune : Maybe (state -> todo -> Bool)
  }
  -> Outcome state result
search r =
  actuallySearch
    (case r.type_ of
      DepthFirst ->
        \rest newTodos -> newTodos ++ rest

      BreadthFirst ->
        \rest newTodos -> rest ++ newTodos
    )
    r.process
    (case r.prune of
      Nothing ->
        \_ _ -> False

      Just pruneFn ->
        pruneFn
    )
    r.initState
    r.initTodos


actuallySearch :
  (List todo -> List todo -> List todo)
  -> (state -> todo -> Step todo state result)
  -> (state -> todo -> Bool)
  -> state
  -> List todo
  -> Outcome state result
actuallySearch addToRest process prune state todos =
  case todos of
    [] ->
      NotFound state

    todo :: rest ->
      if prune state todo then
        -- skip processing this todo
        actuallySearch addToRest process prune state rest

      else
        case process state todo of
          Return newState result ->
            Found newState result

          Stop newState ->
            NotFound newState

          Continue new ->
            actuallySearch
              addToRest
              process
              prune
              new.newState
              (addToRest rest new.addedTodos)
