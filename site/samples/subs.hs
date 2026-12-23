-- background thread only: open the socket once, feed the model
wsSub sink = when bts (websocketConnect "wss://…" sink)

-- main thread only: drive an animation, frame by frame
animSub _ = when mts (eachFrame step)
