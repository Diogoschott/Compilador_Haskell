module Main (main) where

import System.Environment (getArgs)
import System.IO (hSetEncoding, stdout, utf8)
import Lexer (alexScanTokens)
import Parser (parserPrograma)
import Semantico (checkPrograma)
import Result
import CodeGen (gerar)
import System.FilePath (takeBaseName, replaceExtension)

main :: IO ()
main = do
    hSetEncoding stdout utf8   -- garante acentos nas mensagens em qualquer terminal
    args <- getArgs
    let arquivo = case args of
                    (a:_) -> a
                    []    -> "teste.j--"
    codigoFonte <- readFile arquivo

    let tokens = alexScanTokens codigoFonte
    putStrLn "--- Tokens Gerados ---"
    print tokens
    putStrLn ""

    let ast = parserPrograma tokens
    putStrLn "--- ARVORE SINTATICA ABSTRATA (AST) ---"
    print ast
    putStrLn ""

    -- Etapa 2: análise semântica
    let Result (temErro, mensagens, astFinal) = checkPrograma ast
    putStrLn "--- ANALISE SEMANTICA ---"
    if null mensagens then putStrLn "Nenhum erro ou advertencia." else putStr mensagens
    putStrLn ""
    if temErro
      then putStrLn "Compilacao interrompida: existem erros."
      else do
        putStrLn "--- AST FINAL (com conversoes de tipo) ---"
        print astFinal
        putStrLn ""

        -- Etapa 3: geração de código Jasmin
        -- O nome da classe é o nome do arquivo sem extensão (ok.j-- -> ok),
        -- e o .j é salvo ao lado do arquivo fonte (ok.j-- -> ok.j).
        let nomeClasse = takeBaseName arquivo
            arquivoJ   = replaceExtension arquivo "j"
            codigo     = gerar nomeClasse astFinal
        writeFile arquivoJ codigo
        putStrLn "--- CODIGO JASMIN ---"
        putStr codigo
        putStrLn ""
        putStrLn ("Arquivo gerado: " ++ arquivoJ)
        putStrLn ("Para montar:   java -jar jasmin.jar " ++ arquivoJ)
        putStrLn ("Para executar: java " ++ nomeClasse)
