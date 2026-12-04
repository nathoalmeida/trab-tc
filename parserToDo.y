{
module ParserToDo where
import Data.Char (isAlpha, isSpace)
import System.IO (hSetEncoding, stdin, stdout, utf8)
import TLam (Term(..))
}

%name parserlamb
%tokentype { Token }
%error { parseError }

%token
	lam { TokenLam } 
	var { TokenVar $$ }
	'.' { TokenPoint }
	'(' { TokenOB }
	')' { TokenCB }
	
%%

-- Aplicacao associa a esquerda; a abstracao se estende ate o fim do termo.
CalcLamb
    : lam var '.' CalcLamb                   { Abs $2 $4 }
    | AppTerm                                { $1 }

AppTerm
    : AppTerm Atom                           { App $1 $2 }
    | Atom                                   { $1 }

Atom
    : var                                    { Var $1 }
    | '(' CalcLamb ')'                       { $2 }
{

parseError :: [Token] -> a
parseError [] = error "Parse Error: entrada incompleta"
parseError (token:_) = error ("Parse Error perto de " ++ show token)

data Token 
		= TokenVar Char
		| TokenPoint
		| TokenOB
		| TokenCB
		| TokenLam 
	deriving (Eq, Show)

lexer :: String -> [Token]
lexer [] = []
lexer (c:cs)
	| isSpace c = lexer cs
	| c == '\\' || c == 'λ' = TokenLam : lexer cs
	| isAlpha c = TokenVar c : lexer cs
	| c == '.' = TokenPoint : lexer cs
	| c == '(' = TokenOB : lexer cs
	| c == ')' = TokenCB : lexer cs
	| otherwise = error ("Lexer: caractere invalido " ++ show c)


main :: IO ()
main = do
	hSetEncoding stdin utf8
	hSetEncoding stdout utf8
	input <- getContents
	print (parserlamb (lexer input))

}
