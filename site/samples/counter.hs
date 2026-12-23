{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StaticPointers    #-}
module Main where

import Miso hiding (text_)
import qualified Miso.CSS as CSS
import Miso.JSON (FromJSON (..), ToJSON (..), withText)
import Miso.Lens (this, (+=), (-=))
import Miso.Native
import qualified Miso.Native.Element.View.Event as VE

data Action = AddOne | SubtractOne
  deriving (Show, Eq)

instance ToJSON Action where
  toJSON AddOne      = toJSON ("add" :: MisoString)
  toJSON SubtractOne = toJSON ("subtract" :: MisoString)

instance FromJSON Action where
  parseJSON = withText "Action" $ \case
    "add"      -> pure AddOne
    "subtract" -> pure SubtractOne
    _          -> fail "Action: unknown action"

main :: IO ()
main = native nativeEvents (static (mountStatic app))

app :: Component () () Int Action
app = component 0 update_ view_'

update_ :: Action -> Effect () () Int Action
update_ = \case
  AddOne -> (this += 1) >> logCount
  SubtractOne -> (this -= 1) >> logCount
  where
    -- in the device's log (adb logcat, Console.app)
    logCount = get >>= \n -> io_ (consoleLog ("counter: " <> ms (show n)))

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
