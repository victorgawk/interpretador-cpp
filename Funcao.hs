module Funcao where

import Variavel

-- Função: ( nome , retorno , argumentos , instrucoes )
type Funcao = (String, Tipo, [Variavel], [String])

getNomeFuncao (a,b,c,d) = a
getRetornoFuncao (a,b,c,d) = b
getArgumentosFuncao (a,b,c,d) = c
getInstrucoesFuncao (a,b,c,d) = d


projecaoFuncao :: [Funcao] -> (Funcao -> a) -> [a]
projecaoFuncao [] projecao = []
projecaoFuncao (h:t) projecao =
	(projecao h) : (projecaoFuncao t projecao)


findFuncaoByNome :: [Funcao] -> String -> (Bool, Funcao)
findFuncaoByNome [] nome = ( False, ([], Bool, [], []) )
findFuncaoByNome (h:t) nome =
	let n = getNomeFuncao h in
	if n == nome then
		(True, h)
	else
		findFuncaoByNome t nome