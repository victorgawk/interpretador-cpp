module Mensagens where

import Control.Exception	 -- throw, ErrorCall

exibeMsgErro msg = throw (ErrorCall msg)

lexemaInesperado li =
	"lexema inesperado \'" ++ li ++ "\'"

lexemaInesperadoEsperado li le =
	"lexema inesperado \'" ++ li ++ "\' quando se esperava \'" ++ le ++ "\'"

mainRetornaVoid = "funcao \'main\' deve retornar \'void\'"

mainNaoEncontrada = "funcao \'main\' nao encontrada"

idInvalido id = "id invalido \'" ++ id ++ "\'"

tipoInvalido tipo = "tipo invalido \'" ++ tipo ++ "\'"

tipoInvalidoOpAritmetica tipo = "tipo \'" ++ tipo ++ "\' invalido para operacao aritimetica"

lexemaNaoDeclarado lex = "variavel \'" ++ lex ++ "\' nao foi declarada nesse escopo"

funcaoNaoTerminada = "funcao nao terminada corretamente"

nomeReservadoOuJaUsado lex = "\'" ++ lex ++ "\' e reservado ou ja foi declarado nesse escopo"

tipoEsperadoBool n t =
	"variavel \'" ++ n ++ "\' e do tipo \'" ++ t ++ "\' mas era esperado \'bool\'"

tipoEsperadoChar n t =
	"variavel \'" ++ n ++ "\' e do tipo \'" ++ t ++ "\' mas era esperado \'char\'"

tipoEsperadoInt n t =
	"variavel \'" ++ n ++ "\' e do tipo \'" ++ t ++ "\' mas era esperado \'int\'"

tipoEsperadoFloat n t =
	"variavel \'" ++ n ++ "\' e do tipo \'" ++ t ++ "\' mas era esperado \'float\'"
	
tipoEsperadoString n t =
	"variavel \'" ++ n ++ "\' e do tipo \'" ++ t ++ "\' mas era esperado \'string\'"

esperadoArgumentoCout = "esperado argumento depois do \'<<\'"

esperadoArgumentoCin = "esperado argumento depois do \'>>\'"

expressaoInvalida = "expressao invalida"

muitosOperandosOperador op = "muitos operandos para o operador \'" ++ op ++ "\'"

tiposDiferentesCmp op = "espera-se argumentos de mesmo tipo para o operador \'" ++ op ++ "\'"

tipoEsperadoExpr texpr tesp =
	"expressao e do tipo \'" ++ texpr ++ "\' mas era esperado \'" ++ tesp ++ "\'"

qtdArgumentosFuncao = "funcao recebeu uma quantidade diferente de argumentos que era esperado"