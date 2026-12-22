data A
  = {- | x -}
    A Int

newtype B
  = {- | x -}
    B Int
  deriving stock (Show)
  deriving newtype (Eq)

data C
  = {- | x -}
    C {foo :: Int, bar :: Int}
