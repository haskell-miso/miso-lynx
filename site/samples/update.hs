import Miso.Lens (this, (+=), (-=))

app :: Component () () Int Action
app = component 0 update_ view_'

update_ :: Action -> Effect () () Int Action
update_ = \case
  AddOne -> (this += 1) >> logCount
  SubtractOne -> (this -= 1) >> logCount
  where
    -- in the device's log (adb logcat, Console.app)
    logCount = get >>= \n -> io_ (consoleLog ("counter: " <> ms (show n)))
