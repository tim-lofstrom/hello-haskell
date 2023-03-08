import GHC.IO.Handle (hSetBuffering)
import System.IO

nextState :: [String] -> [String]
nextState input = "phonebook>" : command
  where
    command = case input of
      "exit" : xs -> []
      "add" : xs -> "add" : nextState xs
      _ : xs -> nextState xs
      [] -> []

main :: IO ()
main = do
  hSetBuffering stdin LineBuffering
  input <- getContents
  let state = nextState $ lines input
  mapM_ putStrLn state
