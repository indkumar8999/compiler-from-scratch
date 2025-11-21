import Text.Parsec
import Text.Parsec.String
import Text.ParserCombinators.Parsec.Number
import Data.Set (toList, fromList)

type Var = String

data Statement = Comment Var | Print Var | Assign Var Int | Add Var Var | While Var Code deriving (Eq, Show)

type Code = [Statement]

-- part1 -> Parses : String -> Code

statementParser :: Parser Statement
statementParser = try commentsParser <|> try printParser <|> try assignParser <|> try addParser <|> whileParser 


commentsParser :: Parser Statement
commentsParser = Comment <$> (string "//" *> spaces >> many (noneOf "\n"))

printParser :: Parser Statement
printParser = Print <$> (string "print" >> many1 space >> many1 letter)

assignParser :: Parser Statement
assignParser = Assign <$> (many1 letter) <*> (many1 space >> char '=' >> many1 space >> int)

addParser :: Parser Statement
addParser = Add <$> (many1 letter) <*> (many1 space >> string "+=" >> many1 space >> many1 letter)

whileParser :: Parser Statement
whileParser = While <$> (string "while" >> many1 space >> many1 letter) <*> (many1 space >> string "positive" >> many1 space >> char '{' >> many1 space >> many (statementParser <* many1 space ) <* char '}')


codeParser :: Parser Code
codeParser = spaces >> many (statementParser <* many1 space) <* eof

-- part2 -> Code generator : Code -> output.c

statementToC :: Statement -> String
statementToC (Assign v n) = v ++ " = " ++ show n ++ ";"
statementToC (Add a b) = a ++ " += " ++ b ++ ";"
statementToC (Print a) = "printf(\"%d\\n\", " ++ a ++ ");"
statementToC (While v c) = "while ("++ v ++" > 0) {\n" ++ statementsToC c ++ "}"
statementToC (Comment v) = "// " ++ v

statementsToC :: [Statement] -> String
statementsToC statements = unlines (map statementToC statements)

codeToC :: [Statement] -> String
codeToC code = "#include <stdio.h>\nint main(){\n" ++ makeDeclarations (codeVariables code) ++ statementsToC code ++"return 0;\n}"

statementVariables :: Statement -> [Var]
statementVariables (Print v) = [v]
statementVariables (Assign v n) = [v]
statementVariables (Add a b) = [a, b]
statementVariables (While a c) = [a] ++ statementsVariables c
statementVariables (Comment v) = []

statementsVariables :: [Statement] -> [Var]
statementsVariables smts = concat (map statementVariables smts)

declareVariableToString :: Var -> String
declareVariableToString v = "int "++ v ++";\n"

makeDeclarations :: [Var] -> String
makeDeclarations c = unlines (map declareVariableToString c)

codeVariables :: [Statement] -> [Var]
codeVariables code = toList (fromList (statementsVariables code))

main = do
    fileText <- readFile "input.txt"
    let parsed = parse codeParser "input.txt" fileText
    print parsed

    case parsed of
        Left e -> print e
        Right c -> writeFile "output.c" (codeToC c)
