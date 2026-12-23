-- the same tap event, one handler for each thread

-- on the background thread
view_
  [ on "tap" emptyDecoder (\_ _ _ -> Grow) ]
  children

-- on the main thread
view_
  [ event (static (onMain "tap" emptyDecoder onTapMain)) ]
  children
