data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Show)

toCode :: Waypoint -> Char
toCode Red = 'r'
toCode Orange = 'o'
toCode Yellow = 'y'
toCode Green = 'g'
toCode Blue = 'b'
toCode Violet = 'v'