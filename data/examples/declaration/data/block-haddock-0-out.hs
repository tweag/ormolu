data A
  = {- | x -}
    A Int
  | B

data C
  = C Int
  | {- | y -}
    D
  deriving (Show)

data E
  = {- | x -}
    Int :+ Int
  | F

data G = G {- | a number -} Int Bool | H deriving (Show)
