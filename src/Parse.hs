{-# LANGUAGE DerivingStrategies #-}

module Parse (
    BFCommand(..),
    BFProgram,
    parseBFProgram,
) where

data BFCommand
  = Loop [BFCommand]
  | ShiftRight
  | ShiftLeft
  | Increment
  | Decrement
  | ReadInput
  | WriteOutput
  deriving stock (Eq, Show)

type BFProgram = [BFCommand]

parseBFProgram :: String -> Maybe BFProgram
parseBFProgram input = reverse . head <$> go input [[]]
  where
    go :: String -> [BFProgram] -> Maybe [BFProgram]
    go [] ps = Just ps
    go _ [] = Nothing
    go ('[' : s) ps = go s ([] : ps)
    go (']' : s) (p1 : p2 : ps) = go s ((Loop (reverse p1) : p2) : ps)
    go (']' : _) _ = Nothing
    go (c : s) (p : ps) = go s ((parseSimple c : p) : ps)

    parseSimple :: Char -> BFCommand
    parseSimple '>' = ShiftRight
    parseSimple '<' = ShiftLeft
    parseSimple '+' = Increment
    parseSimple '-' = Decrement
    parseSimple ',' = ReadInput
    parseSimple '.' = WriteOutput
    parseSimple ch = error $ "Unexpected char to parse " ++ [ch]
