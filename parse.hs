import Data.List ((\\))
import Text.Parsec
import Text.Parsec.String
import System.Environment (getArgs)

-- constants
indent :: Int
indent = 2

indentLabel :: Int -> String
indentLabel l = "level-" ++ show l ++ " indent (" ++ show l ++ " spaces each)"

type Name = String
data Wikiwiki =
  Cat {name :: Name, w :: [Wikiwiki]} |
  Node {name :: Name}
  deriving Show

parseName :: Parser Name
parseName = (:) <$> oneOf nameSet <*> (many . oneOf) (' ' : '-' : '~' : nameSet)
  where
    nameSet =
      (['a' .. 'z'] ++
       ['A' .. 'Z'] ++
       ['0' .. '9'] ++
       [' ', '+', ',', '-', '.', '@', '_', '~']
      )
      \\ [' ', '-', '~']

-- :3
parseCatix :: Parser Wikiwiki
parseCatix = fmap (Cat "root") (many parseCat)

parseCat :: Parser Wikiwiki
parseCat =
  do
  name <- parseName <* (char ':' <?> "mapper (:)") <* newline
  w <- many (parseContent 1)
  return (Cat name w)

parseContent :: Int -> Parser Wikiwiki
parseContent level =
  do
  -- It's all encoded in indentation!
  try (count level (string (replicate indent ' ') <?> indentLabel level))
  name <- parseName <* ((lookAhead . oneOf) "\n:")
  sep <- anyChar
  case sep of
    '\n' -> return (Node name)
    ':' -> newline *> fmap (Cat name) (many (parseContent (level + 1)))

type YAML = String
format :: Wikiwiki -> YAML
format (Cat "root" w) = concat (map format w)
format (Cat name w) =
  name ++ ":\n" ++
  (unlines . map (replicate indent ' ' ++) . lines) (concat (map format w))
format (Node name) = name ++ "\n"

debug :: String -> IO ()
debug = either print (putStr . format) . parse parseCatix "category index"

main :: IO ()
main =
  getArgs >>= \args ->
    case args of
      ["-d"] ->
        getContents >>= debug
      [] ->
        getContents >>= either print print . parse parseCatix "category index"
      _ -> error "Unknown arguments."
