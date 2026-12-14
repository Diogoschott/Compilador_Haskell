{
module Parser where

import Lexer
import AST
}

%name parserPrograma
%tokentype { Token }
%error { parseError }

%token
    int         { TokenIntKw }
    double      { TokenDoubleKw }
    string      { TokenStringKw }
    void        { TokenVoid }
    if          { TokenIf }
    else        { TokenElse }
    while       { TokenWhile }
    return      { TokenReturn }
    print       { TokenPrint }
    read        { TokenRead }
    do          { TokenDo }
    '+='        { TokenMaisIgual}
    '+'         { TokenMais }
    '-'         { TokenMenos }
    '*'         { TokenVezes }
    '/'         { TokenDivisao }
    '<'         { TokenMenorque }
    '>'         { TokenMaiorque }
    '<='        { TokenMenorIgualque }
    '>='        { TokenMaiorIgualque }
    '=='        { TokenIgualIgual }
    '/='        { TokenDiferente }
    '='         { TokenAtribuicao }
    '&&'        { TokenE }
    '||'        { TokenOU }
    '!'         { TokenNot }
    '('         { TokenAbreParenteses }
    ')'         { TokenFechaParenteses }
    '{'         { TokenAbreChaves }
    '}'         { TokenFechaChaves }
    ','         { TokenVirgula }
    ';'         { TokenPontoeVirgula }
    NUM         { TokenNum $$ }
    DNUM        { TokenDoubleNum $$ }
    ID          { TokenId $$ }
    STR         { TokenStringLiteral $$ }

-- Definição de precedência e associatividade para evitar ambiguidades
%left '||'
%left '&&'
%nonassoc '==' '/=' '<' '>' '<=' '>='
%left '+' '-'
%left '*' '/'
%right '!'

%%


-- ListaFuncoes devolve uma lista de pares (assinatura, corpo).
-- BlocoPrincipal devolve um par (variaveis locais, comandos).
Programa : ListaFuncoes BlocoPrincipal { Prog (map fst $1) (map snd $1) (fst $2) (snd $2) }
         | BlocoPrincipal              { Prog [] [] (fst $1) (snd $1) }

ListaFuncoes : ListaFuncoes Funcao { $1 ++ [$2] }
             | Funcao              { [$1] }

-- Cada funcao gera: (entrada da tabela global, (nome, parametros ++ locais, corpo))
Funcao : TipoRet ID '(' ParamFormais ')' BlocoPrincipal { ($2 :->: ($4, $1), ($2, $4 ++ fst $6, snd $6)) }
       | TipoRet ID '(' ')' BlocoPrincipal              { ($2 :->: ([], $1), ($2, fst $5, snd $5)) }

TipoRet : Tipo { $1 }
        | void { TVoid }

ParamFormais : ParamFormais ',' ParamFormal { $1 ++ [$3] }
             | ParamFormal                  { [$1] }

ParamFormal : Tipo ID { $2 :#: ($1, 0) } 

BlocoPrincipal : '{' Declaracoes ListaCmd '}' { ($2, $3) }
               | '{' ListaCmd '}'             { ([], $2) }

Declaracoes : Declaracoes Declaracao { $1 ++ $2 }
            | Declaracao             { $1 }

Declaracao : Tipo ListaId ';' { map (\id -> id :#: ($1, 0)) $2 }

Tipo : int    { TInt } 
     | double { TDouble }
     | string { TString }

ListaId : ListaId ',' ID { $1 ++ [$3] }
        | ID             { [$1] }

Bloco : '{' ListaCmd '}' { $2 }

ListaCmd : ListaCmd Comando { $1 ++ [$2] }
         | Comando          { [$1] }

Comando : CmdSe        { $1 }
        | CmdEnquanto  { $1 }
        | CmdAtrib     { $1 }
        | CmdEscrita   { $1 }
        | CmdLeitura   { $1 }
        | Retorno      { $1 }
        | ChamadaProc  { $1 }

CmdSe : if '(' ExprL ')' Bloco else Bloco { If $3 $5 $7 }
      | if '(' ExprL ')' Bloco            { If $3 $5 [] }

CmdEnquanto : while '(' ExprL ')' Bloco { While $3 $5 }

CmdDoWhilee: do Bloco while '(' ExprL ')' {DoWhile $2 $5}

CmdAtrib : ID '=' ExprAritmetica ';' { Atrib $1 $3 }
         | ID '=' STR ';'            { Atrib $1 (Lit $3) }

CmdMaisIgual : ID '+=' ExprAritmetica ';'{Atrib $1 (Add (IdVar $1) $3) }

CmdEscrita : print '(' ExprAritmetica ')' ';' { Imp $3 }
           | print '(' STR ')' ';'            { Imp (Lit $3) }

CmdLeitura : read '(' ID ')' ';' { Leitura $3 }

Retorno : return ExprAritmetica ';' { Ret (Just $2) }
        | return STR ';'            { Ret (Just (Lit $2)) }
        | return ';'                { Ret Nothing }

ChamadaProc : ChamadaFuncao ';' { Proc (fst $1) (snd $1) }

ChamadaFuncao : ID '(' ParamReais ')' { ($1, $3) }
              | ID '(' ')'            { ($1, []) }

ParamReais : ParamReais ',' ExprAritmetica { $1 ++ [$3] }
           | ParamReais ',' STR            { $1 ++ [Lit $3] }
           | ExprAritmetica                { [$1] }
           | STR                           { [Lit $1] }



ExprL : ExprL '||' ExprL { Or $1 $3 }
      | ExprL '&&' ExprL { And $1 $3 }
      | '!' ExprL        { Not $2 }
      | ExprR            { Rel $1 }
      | '(' ExprL ')'    { $2 }


ExprR : ExprAritmetica '==' ExprAritmetica { Req $1 $3 }
      | ExprAritmetica '/=' ExprAritmetica { Rdif $1 $3 }
      | ExprAritmetica '<' ExprAritmetica  { Rlt $1 $3 }
      | ExprAritmetica '>' ExprAritmetica  { Rgt $1 $3 }
      | ExprAritmetica '<=' ExprAritmetica { Rle $1 $3 }
      | ExprAritmetica '>=' ExprAritmetica { Rge $1 $3 }
      | '(' ExprR ')'                      { $2 }


ExprAritmetica : ExprAritmetica '+' ExprAritmetica { Add $1 $3 }
               | ExprAritmetica '-' ExprAritmetica { Sub $1 $3 }
               | ExprAritmetica '*' ExprAritmetica { Mul $1 $3 }
               | ExprAritmetica '/' ExprAritmetica { Div $1 $3 }
               | '-' ExprAritmetica %prec '!'      { Neg $2 }
               | '(' ExprAritmetica ')'            { $2 }
               | ID                                { IdVar $1 }
               | NUM                               { Const (CInt $1) }
               | DNUM                              { Const (CDouble $1) }
               | ChamadaFuncao                     { Chamada (fst $1) (snd $1) }

{
parseError :: [Token] -> a
parseError toks = error $ "Erro de sintaxe próximo aos tokens: " ++ show (take 5 toks)
}