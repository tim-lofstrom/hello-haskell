import Data.Map
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import GHC.IO.Handle (hSetBuffering)
import System.IO

type State = (Code, Map [Char] [Char])

data Code = Ok | Terminate String | InvalidInput String deriving (Show)

data Command = Add | Change | Lookup | Alias | Exit | InvalidCommand | NoCommand

prompt :: [Char]
prompt = "phonebook>"

initialState :: State
initialState = (Ok, Map.empty)

myPrint :: Maybe String -> IO ()
myPrint (Just x) = putStrLn x
myPrint Nothing = pure ()

help :: Command -> IO ()
help Add = do putStrLn "\nUsage: add name number\n\nExample: add tim 123"
help Change = do putStrLn "\nUsage: change name number\n\nExample: change tim 321"
help Lookup = do putStrLn "\nUsage: lookup name\n\nExample: lookup tim"
help Alias = do putStrLn "\nUsage: alias name newname\n\nExample: alias tim timpa"
help _ = do pure ()

perform :: Command -> [String] -> State -> IO State
perform Add (name : number : _) (code, state) = pure (Ok, insert name number state)
perform Change (name : number : _) (code, state) = pure (Ok, insert name number state)
perform Lookup (name : _) (code, state) = do myPrint (Map.lookup name state); pure (Ok, state)
perform Alias (name : _) (code, state) = pure (Ok, state)
perform Add _ (code, state) = do help Add; pure (Ok, state)
perform Change _ (code, state) = do help Add; pure (Ok, state)
perform Lookup _ (code, state) = do help Lookup; pure (Ok, state)
perform Alias _ (code, state) = do help Alias; pure (Ok, state)
perform Exit [] (code, state) =  pure (Terminate "Godbye!", state)
perform NoCommand [] state = pure state
perform _ _ (code, state) = pure (InvalidInput "No such command", state)

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (x : xs) = Just x

safeTail :: [a] -> Maybe [a]
safeTail [] = Just []
safeTail (x : xs) = Just xs

parseCommand command =
  case command of
    "add" -> Add
    "change" -> Change
    "lookup" -> Lookup
    "alias" -> Alias
    "exit" -> Exit
    (x : xs) -> InvalidCommand
    _ -> NoCommand

nextState :: [Char] -> Map [Char] [Char] -> IO State
nextState line state = do
  let parts = words line
      command = parseCommand (fromMaybe "" (safeHead parts))
      args = fromMaybe [] (safeTail parts)
   in perform command args (Ok, state)

program :: State -> IO State
program (Terminate msg, state) = do putStrLn msg; pure (Ok, state)
program (InvalidInput msg, state) = do putStrLn msg; program (Ok, state)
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
