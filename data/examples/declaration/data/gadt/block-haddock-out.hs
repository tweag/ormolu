data A where
  {- | x -}
  A :: Int -> A
  B :: A
  deriving (Show)

data C where
  C ::
    -- | a number
    Int ->
    C
  D :: C
