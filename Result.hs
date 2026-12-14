module Result where

-- Result a = (houve erro?, mensagens acumuladas, valor)
-- A mônada carrega, junto com o valor, o "diário" de erros/advertências.
data Result a = Result (Bool, String, a) deriving Show

instance Functor Result where
  fmap f (Result (b, s, a)) = Result (b, s, f a)

instance Applicative Result where
  pure a = Result (False, "", a)
  Result (b1, s1, f) <*> Result (b2, s2, x) = Result (b1 || b2, s1 <> s2, f x)

instance Monad Result where
  -- return a = Result (False, "", a)
  Result (b, s, a) >>= f = let Result (b', s', a') = f a in Result (b || b', s ++ s', a')

-- Erro: liga a flag Bool e registra a mensagem.
errorMsg :: String -> Result ()
errorMsg s = Result (True, "Erro:" ++ s ++ "\n", ())

-- Advertência: só registra a mensagem; a flag de erro continua False.
warningMsg :: String -> Result ()
warningMsg s = Result (False, "Advertencia:" ++ s ++ "\n", ())
