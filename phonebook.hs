import Data.Map
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import GHC.IO.Handle (hSetBuffering)
import System.IO

type State = (Int, Map [Char] [Char])

prompt :: [Char]
prompt = "phonebook>"

initialState :: State
initialState = (0, Map.empty)

myPrint :: Maybe String -> IO ()
myPrint (Just x) = putStrLn x
myPrint Nothing = pure ()

perform :: String -> [String] -> State -> IO State
perform "add" (name : number : _) (code, state) = pure (0, insert name number state)
perform "lookup" (name : _) (code, state) = do myPrint (Map.lookup name state); pure (0, state)
perform "exit" [] (code, state) = pure (-1, state)
perform _ [] state = pure state
perform _ args state = do putStrLn "No such command!"; pure state

program :: State -> IO State
program (-1, state) = do putStrLn "Godbye!"; pure (-1, state)
program (code, state) = do
  putStr prompt
  line <- getLine
  let parts = words line
      command = head parts
      args = tail parts
    in do
      newState <- perform command args (0, state)
      print newState
      program newState

main :: IO ()
main = do
  hSetBuffering stdin LineBuffering
  program initialState
  pure ()
