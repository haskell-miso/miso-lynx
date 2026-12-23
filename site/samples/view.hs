view_' :: Int -> View () () Int Action
view_' n =
  view_
    [ CSS.style_ [ CSS.width "100%", CSS.height "100vh", CSS.padding "24px"
                 , CSS.backgroundColor CSS.white ] ]
    [ text_ [ CSS.style_ [ CSS.fontSize "24px", CSS.marginBottom "16px" ] ] [ "my-app" ]
    , button AddOne "+" CSS.steelblue
    , text_ [ CSS.style_ [ CSS.fontSize "32px", CSS.margin "16px" ] ] [ text (ms (show n)) ]
    , button SubtractOne "-" CSS.indianred
    ]

button :: Action -> MisoString -> CSS.Color -> View () () Int Action
button action label colour =
  view_
    [ VE.onTap action
    , CSS.style_ [ CSS.backgroundColor colour, CSS.height "80px", CSS.borderRadius "10px"
                 , CSS.alignItems "center", CSS.justifyContent "center" ]
    ]
    [ text_ [ CSS.style_ [ CSS.fontSize "32px", CSS.color CSS.white ] ] [ text label ] ]
