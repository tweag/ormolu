data A where { {- | x -} A :: Int -> A; B :: A } deriving (Show)

data C where { C :: Int {- ^ a number -} -> C; D :: C }
