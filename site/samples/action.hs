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
