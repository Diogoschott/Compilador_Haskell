{
module Lexer where
}

%wrapper "basic"


$digit = 0-9
$alpha = [a-zA-Z]

-- Aqui começam as regras. Se bater com a regex, gera o token
tokens :-
  $white+       ; -- Ponto e vírgula sozinho significa "ignore isso"
  "int"         {\s -> TokenIntKw }
  "double"      {\s -> TokenDoubleKw }
  "string"      {\s -> TokenStringKw }
  "+"           {\s -> TokenMais }
  "+="          {\s -> TokenMaisIgual}
  "-"           {\s -> TokenMenos }
  "*"           {\s -> TokenVezes }
  "/"           {\s -> TokenDivisao}
  "<"           {\s -> TokenMenorque } 
  ">"           {\s -> TokenMaiorque }
  "<="          {\s -> TokenMenorIgualque } 
  ">="          {\s -> TokenMaiorIgualque }
  "="           {\s -> TokenAtribuicao }
  "/="          {\s -> TokenDiferente}
  "&&"          {\s -> TokenE}
  "||"          {\s -> TokenOU}
  "!"           {\s -> TokenNot}
  "=="          {\s -> TokenIgualIgual}
  "print"       {\s -> TokenPrint}
  "read"        {\s -> TokenRead}
  "while"       {\s -> TokenWhile}
  "do"          {\s -> TokenDo}
  "return"      {\s -> TokenReturn}
  "if"          {\s -> TokenIf}
  "else"        {\s -> TokenElse}
  "void"        {\s -> TokenVoid}
  "("           {\s -> TokenAbreParenteses}
  ")"           {\s -> TokenFechaParenteses}
  "{"           {\s -> TokenAbreChaves}
  "}"           {\s -> TokenFechaChaves}
  ","           {\s -> TokenVirgula}
  ";"           {\s -> TokenPontoeVirgula}
  $digit+       { \s -> TokenNum (read s) }
  $alpha [$alpha $digit]* { \s -> TokenId s }
  $digit+ \. $digit+ {\s -> TokenDoubleNum (read s)}
  \" [^\"]* \" { \s -> TokenStringLiteral s }


{
data Token
  = TokenIntKw
  | TokenDoubleKw
  | TokenStringKw
  | TokenVoid
  | TokenIf
  | TokenElse
  | TokenWhile
  | TokenDo
  | TokenReturn
  | TokenPrint
  | TokenRead
  | TokenMais
  | TokenMaisIgual
  | TokenMenos
  | TokenVezes
  | TokenDivisao
  | TokenMenorque
  | TokenMaiorque
  | TokenMenorIgualque
  | TokenMaiorIgualque
  | TokenIgualIgual
  | TokenDiferente
  | TokenAtribuicao
  | TokenE
  | TokenOU
  | TokenNot
  | TokenAbreParenteses
  | TokenFechaParenteses
  | TokenAbreChaves
  | TokenFechaChaves
  | TokenVirgula
  | TokenPontoeVirgula
  | TokenNum Int
  | TokenDoubleNum Double
  | TokenId String
  | TokenStringLiteral String
  deriving (Eq, Show)
}