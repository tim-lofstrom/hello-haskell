import Data.Map
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import GHC.IO.Handle (hSetBuffering)
import System.IO

parseCommand command =
  case command of
    "add" -> Add
    "lookup" -> Lookup
    _ -> NoCommand

data Code = Ok | Exit deriving (Show)

data Command
  = Add
  | Lookup
  | NoCommand
  deriving (Eq, Ord, Show, Read, Bounded, Enum)

type State = (Code, Map [Char] [Char])

prompt :: [Char]
prompt = "phonebook>"

initialState :: State
initialState = (Ok, Map.empty)

myPrint :: Maybe String -> IO ()
myPrint (Just x) = putStrLn x
myPrint Nothing = pure ()

help :: String -> IO ()
help "add" = do putStrLn "\nUsage: add name number\n\nExample: add tim 123"
help _ = do pure ()

perform :: String -> [String] -> State -> IO State
perform "add" (name : number : _) (code, state) = pure (Ok, insert name number state)
perform "add" _ (code, state) = do help "add"; pure (Ok, state)
perform "lookup" (name : _) (code, state) = do myPrint (Map.lookup name state); pure (Ok, state)
perform "lookup" _ (code, state) = do help "lookup"; pure (Ok, state)
perform "exit" [] (code, state) = do putStrLn "Godbye!"; pure (Exit, state)
perform "" [] state = pure state
perform _ _ state = do putStrLn "No such command!"; pure state

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x : xs) = Just x

safeTail :: [a] -> Maybe [a]
safeTail [] = Just []
safeTail (x : xs) = Just xs

nextState :: [Char] -> Map [Char] [Char] -> IO State
nextState line state = do
  let parts = words line
      command = fromMaybe "" (safeHead parts)
      args = fromMaybe [] (safeTail parts)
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
