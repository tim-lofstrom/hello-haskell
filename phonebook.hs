import Data.Map
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import GHC.IO.Handle (hSetBuffering)
import System.IO

data Code = Ok | Exit deriving (Show)

type State = (Code, Map [Char] [Char])

prompt :: [Char]
prompt = "phonebook>"

initialState :: State
initialState = (Ok, Map.empty)

myPrint :: Maybe String -> IO ()
myPrint (Just x) = putStrLn x
myPrint Nothing = pure ()

perform :: String -> [String] -> State -> IO State
perform "add" (name : number : _) (code, state) = pure (Ok, insert name number state)
perform "lookup" (name : _) (code, state) = do myPrint (Map.lookup name state); pure (Ok, state)
perform "exit" [] (code, state) = do putStrLn "Godbye!"; pure (Exit, state)
perform _ [] state = pure state
perform _ args state = do putStrLn "No such command!"; pure state

nextState :: [Char] -> Map [Char] [Char] -> IO State
nextState line state = do
  let parts = words line
      command = head parts
      args = tail parts
   in perform command args (Ok, state)

program :: State -> IO State
program (Exit, state) = pure (Exit, state)
program (code, state) = do
  putStr prompt
  line <- getLine
  newState <- nextState line state
  program newState

main :: IO ()
main = do
  hSetBuffering stdin LineBuffering
  program initialState
  pure ()
