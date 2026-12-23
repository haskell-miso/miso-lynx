followSub :: Sub Model Action
followSub _ = when mts $ eachFrame $ \_ts -> do
  offset <- readMainThreadRef dragRef
  setStylePropertyTransform card
    [ CSS.translateX (CSS.px offset) ]
  -- keep looping while a drag is active
  readMainThreadRef dragging
