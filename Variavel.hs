module Variavel where

import Mensagens


data Tipo = Bool | Char | Int | Float | Void | String

data Valor = BoolV Bool | CharV Char | IntV Int | FloatV Float | VoidV | StringV String

{-
 - Lê uma string e retorna seu valor correspondente pré-inicializado.
 - Exemplo: stringToValor "int" == IntV 0
 -}
stringToValor :: String -> Valor
stringToValor str
	| str == "bool" = BoolV False
	| str == "char" = CharV '\0'
	| str == "int" = IntV 0
	| str == "float" = FloatV 0.0
	| str == "string" = StringV ""


palavrasReservadas = ["return","cout","cin","if","else","while","true","false"]

getTipoFromValor (BoolV x) = Bool
getTipoFromValor (CharV x) = Char
getTipoFromValor (IntV x) = Int
getTipoFromValor (FloatV x) = Float

tiposVar = ["bool", "char", "int", "float", "string"]

tipos = tiposVar ++ ["void"]

-- Lê uma string e retorna seu tipo correspondente.
stringToTipo :: String -> Tipo
stringToTipo str
	| str == "bool" = Bool
	| str == "char" = Char
	| str == "int" = Int
	| str == "float" = Float
	| str == "void" = Void
	| str == "string" = String

tipoToString :: Tipo -> String
tipoToString Bool = "bool"
tipoToString Char = "char"
tipoToString Int = "int"
tipoToString Float = "float"
tipoToString Void = "void"
tipoToString String = "string"


equalsTipo Bool Bool = True
equalsTipo Char Char = True
equalsTipo Int Int = True
equalsTipo Float Float = True
equalsTipo Void Void = True
equalsTipo String String = True
equalsTipo _ _ = False


-- Variável: ( nome , tipo valor , escopo )
type Variavel = (String, Valor, String)

-- Retorna o primeiro elemento de uma tupla de dois elementos.
--get1De2 (a,b) = a

{-
 - Imprime uma lista de variáveis.
 - Casos de teste:
 - printVariaveis ( get1De2 ( argumentosFuncao "int a, int b, int c)" ) )
 -}
printVariaveis [] = putStr ""
printVariaveis (h:t) =
	do putStr (printVariavel h ++ "\n")
	   printVariaveis t


-- Imprime uma variável.
printVariavel h =
	let valor = getTipoValorVariavel h in
	"Nome: " ++ getNomeVariavel h ++ " , " ++
	printValor valor ++ " , Escopo: " ++ getEscopoVariavel h



-- Imprime um valor.
printValor :: Valor -> String
printValor (BoolV x) = "Booleano: " ++ (show x)
printValor (CharV x) = "Caractere: " ++ (show x)
printValor (IntV x) = "Inteiro: " ++ (show x)
printValor (FloatV x) = "Flutuante: " ++ (show x)
printValor (StringV x) = "String: " ++ (show x)


getNomeVariavel (a,b,c) = a
getTipoValorVariavel (a,b,c) = b
getEscopoVariavel (a,b,c) = c


getTipoVariavel (a, BoolV val, c) = Bool
getTipoVariavel (a, CharV val, c) = Char
getTipoVariavel (a, IntV val, c) = Int
getTipoVariavel (a, FloatV val, c) = Float
getTipoVariavel (a, StringV val, c) = String

getValorVariavelBool (n, BoolV val, e) = val
getValorVariavelBool (a,b,c) =
	exibeMsgErro (  tipoEsperadoBool a ( tipoToString (getTipoFromValor b) )  )

getValorVariavelChar (n, CharV val, e) = val
getValorVariavelChar (a,b,c) =
	exibeMsgErro (  tipoEsperadoChar a ( tipoToString (getTipoFromValor b) )  )

getValorVariavelInt (n, IntV val, e) = val
getValorVariavelInt (a,b,c) =
	exibeMsgErro (  tipoEsperadoInt a ( tipoToString (getTipoFromValor b) )  )

getValorVariavelFloat (n, FloatV val, e) = val
getValorVariavelFloat (n, IntV val, e) = read(show val)::Float
getValorVariavelFloat (a,b,c) =
	exibeMsgErro (  tipoEsperadoFloat a ( tipoToString (getTipoFromValor b) )  )

getValorVariavelString (n, StringV val, e) = val
getValorVariavelString (a,b,c) =
	exibeMsgErro (  tipoEsperadoString a ( tipoToString (getTipoFromValor b) )  )


getValorBool (BoolV val) = val
getValorChar (CharV val) = val
getValorInt (IntV val) = val
getValorFloat (FloatV val) = val
getValorString (StringV val) = val


projecaoVariaveis :: [Variavel] -> (Variavel -> a) -> [a]
projecaoVariaveis [] projecao = []
projecaoVariaveis (h:t) projecao =
	(projecao h) : (projecaoVariaveis t projecao)


--(status, variavel) = findVariavelByNome (argumentos ++ variaveis) lexema
findVariavelByNome variaveis nome =
	findVariavelByNomeRecur [] variaveis nome


findVariavelByNomeRecur :: [Variavel] -> [Variavel] -> String ->
					  (Bool, Variavel, [Variavel], [Variavel])
findVariavelByNomeRecur _ [] nome = ( False, ([], BoolV False, []), [], [] )
findVariavelByNomeRecur variaveisEsq (h:t) nome =
	let n = getNomeVariavel h in
	if n == nome then
		(True, h, variaveisEsq, t)
	else
		findVariavelByNomeRecur (variaveisEsq ++ [h]) t nome
