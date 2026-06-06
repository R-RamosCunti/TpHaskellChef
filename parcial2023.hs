--TpHakellChef

--PARTE A 

--partipantes

data Participante = UnPartipante {
    nombre :: String,
    trucosDeCocina :: Trucos,
    platoEspecialidad :: Plato
} 

type Participantes = [ Participante ]

type Truco = Plato -> Plato
type Trucos = [ Truco ]

data Plato = UnPlato {
    nombrePlato :: String,
    dificultad :: Int,
    ingredientes :: Ingredientes
} deriving (Show)

type Platos = [ Plato ]

data Ingrediente = UnIngrediente {
    nombreIngrediente :: String,
    gramosNecesarios :: Int
} deriving (Show)

type Ingredientes = [ Ingrediente ]
--Trucos

--endulzar
endulzar :: Int -> Truco
endulzar unosGramosAzucar unPlato = unPlato{ ingredientes = UnIngrediente "Azucar" unosGramosAzucar : ingredientes unPlato }

--salar que es flama????
salar :: Int -> Truco
salar unosGramosSal unPlato = unPlato{ ingredientes = UnIngrediente "Sal" unosGramosSal : ingredientes unPlato  }

--darSabor
darSabor :: Int -> Int -> Truco
darSabor unosGramosSal unosGramosAzucar unPlato = endulzar unosGramosAzucar.salar unosGramosSal $ unPlato

--duplicarPorcion
duplicarPorcion :: Truco
duplicarPorcion unPlato = duplicarGramosIngredientes unPlato

duplicarGramosIngredientes :: Truco
duplicarGramosIngredientes unPlato = unPlato{ingredientes = duplicarIngredientes (ingredientes unPlato)}

duplicarIngredientes :: Ingredientes -> Ingredientes
duplicarIngredientes unosIngredientes = map duplicar unosIngredientes

duplicar :: Ingrediente -> Ingrediente
duplicar unIngrediente = unIngrediente{gramosNecesarios = (gramosNecesarios unIngrediente) *2 }

--simplificar
simplificar :: Truco
simplificar unPlato
    | esUnBardo unPlato = disminuirDificultadA 5. quitarIngredientesLigeros $ unPlato
    | otherwise = unPlato

--EsUnBardo
esUnBardo :: Plato -> Bool
esUnBardo unPlato = tieneMasComponentes 5 unPlato && dificultadMayor 7 unPlato

tieneMasComponentes :: Int -> Plato -> Bool
tieneMasComponentes unNumero unPlato = cantidadComponentes unPlato >= unNumero

cantidadComponentes :: Plato -> Int
cantidadComponentes unPlato = length (ingredientes unPlato)

dificultadMayor :: Int -> Plato -> Bool
dificultadMayor unNumero unPlato = dificultad unPlato >= unNumero

--Conssecuencia si es un Bardo
disminuirDificultadA :: Int -> Truco
disminuirDificultadA unNumero unPlato = unPlato{dificultad = unNumero}

quitarIngredientesLigeros :: Truco
quitarIngredientesLigeros unPlato = filtrarIngredientesLigeros unPlato

filtrarIngredientesLigeros :: Truco
filtrarIngredientesLigeros unPlato = unPlato{ingredientes = filter (not.esPesado) (ingredientes unPlato)}

esPesado :: Ingrediente -> Bool
esPesado unIngrediente = gramosNecesarios unIngrediente >= 10

--es?
type Restriccion = Plato -> Bool
--esVegano
esVegano :: Restriccion
esVegano unPlato = (not.tiene "Carne" $ unPlato) && (not.tiene "Huevos" $ unPlato) && (not.tieneLacteos $ unPlato)

tiene :: String -> Restriccion
tiene unaRestriccion unPlato = any (verIngrediente unaRestriccion) (ingredientes unPlato)

verIngrediente :: String -> Ingrediente -> Bool
verIngrediente unaRestriccion unIngrediente = unaRestriccion == nombreIngrediente unIngrediente

tieneLacteos :: Restriccion
tieneLacteos unPlato = tiene "Leche" unPlato || tiene "Queso" unPlato
--esSinTacc
esSinTacc :: Restriccion
esSinTacc unPlato = not.tieneTacc $ unPlato

tieneTacc :: Restriccion
tieneTacc unPlato = tiene "Trigo" unPlato || tiene "Avena" unPlato || tiene "Cebada" unPlato || tiene "Centeno" unPlato

--esComplejo
esComplejo :: Restriccion
esComplejo unPlato = esUnBardo unPlato

--noAptoHipertension
noAptoHipertension :: Restriccion
noAptoHipertension unPlato = tieneMuchaSal unPlato

tieneMuchaSal :: Restriccion
tieneMuchaSal unPlato = (tiene "Sal" unPlato) && esSalado unPlato

esSalado :: Restriccion
esSalado unPlato = masDeNGramosDeSal 2 unPlato

masDeNGramosDeSal :: Int -> Restriccion
masDeNGramosDeSal n unPlato = (gramosDeSal (ingredientes unPlato) ) > n

gramosDeSal :: Ingredientes -> Int
gramosDeSal unPlato = darlosGramosTotales.filtrarIngredienteSal $ unPlato

darlosGramosTotales :: Ingredientes -> Int
darlosGramosTotales unosIngredientes =  sum. map gramosNecesariosDelIngrediente $ unosIngredientes

gramosNecesariosDelIngrediente :: Ingrediente -> Int
gramosNecesariosDelIngrediente unIngrediente = gramosNecesarios unIngrediente

filtrarIngredienteSal :: Ingredientes -> Ingredientes
filtrarIngredienteSal unosIngredientes = filter (es "Sal") (unosIngredientes)

es :: String -> Ingrediente -> Bool
es unParametro unIngrediente = (nombreIngrediente unIngrediente) == unParametro

--PARTE B
--PepeRonccino y su plato

pepeRonccino :: Participante
pepeRonccino = UnPartipante {
    nombre = "Pepe Ronccino",
    trucosDeCocina = [endulzar 5, salar 2, simplificar, duplicarPorcion],
    platoEspecialidad = especialidadPepe
}

especialidadPepe :: Plato
especialidadPepe = UnPlato {
    nombrePlato = "Fideos con pesto y queso",
    dificultad = 7,
    ingredientes = [salEspecialidadPepe, albahacaEspecialidadPepe, fideosEspecialidadPepe, ajoEspecialidadPepe, quesoEspecialidadPepe, nuezEspecialidadPepe]
}

salEspecialidadPepe :: Ingrediente
salEspecialidadPepe = UnIngrediente {
    nombreIngrediente = "Sal",
    gramosNecesarios = 3
}

albahacaEspecialidadPepe :: Ingrediente
albahacaEspecialidadPepe = UnIngrediente {
    nombreIngrediente = "Albahaca",
    gramosNecesarios = 45
}

fideosEspecialidadPepe :: Ingrediente
fideosEspecialidadPepe = UnIngrediente {
    nombreIngrediente = "Fideos",
    gramosNecesarios = 400
}

ajoEspecialidadPepe :: Ingrediente
ajoEspecialidadPepe = UnIngrediente {
    nombreIngrediente = "Ajo",
    gramosNecesarios = 15
}

quesoEspecialidadPepe :: Ingrediente
quesoEspecialidadPepe = UnIngrediente {
    nombreIngrediente = "Queso",
    gramosNecesarios = 55
}

nuezEspecialidadPepe :: Ingrediente
nuezEspecialidadPepe = UnIngrediente {
    nombreIngrediente = "Nuez moscada",
    gramosNecesarios = 10
}

--PARTE C
--cocinar 
cocinar :: Participante -> Plato
cocinar unParticipante = mostrarPlatoEspecialidad.aplicarTodosLosTrucos (trucosDeCocina unParticipante) $ unParticipante 

mostrarPlatoEspecialidad :: Participante -> Plato
mostrarPlatoEspecialidad unParticipante = platoEspecialidad unParticipante

aplicarTodosLosTrucos :: Trucos -> Participante -> Participante
aplicarTodosLosTrucos unosTrucos unParticipante = unParticipante { platoEspecialidad = aplicarTrucos unosTrucos (platoEspecialidad unParticipante)}

aplicarTrucos :: Trucos -> Truco
aplicarTrucos unosTrucos unPlato = aplicarUnosTrucos unosTrucos unPlato

aplicarUnosTrucos :: Trucos -> Truco
aplicarUnosTrucos unosTrucos unPlato = foldl aplicarUnTruco unPlato unosTrucos

aplicarUnTruco :: Plato -> Truco -> Plato
aplicarUnTruco unPlato unTruco  = unTruco unPlato

--esMejorQue
esMejorQue :: Plato -> Plato -> Plato
esMejorQue plato1 plato2 
    | esMasDificil plato1 plato2 && seNecesitanMenosIngredientes plato1 plato2 = plato1 
    | esMasDificil plato2 plato1 && seNecesitanMenosIngredientes plato2 plato1 = plato2

esMasDificil :: Plato -> Plato -> Bool
esMasDificil unPlato otroPlato = dificultad unPlato > dificultad otroPlato

seNecesitanMenosIngredientes :: Plato -> Plato -> Bool
seNecesitanMenosIngredientes unPlato otroPlato = darlosGramosTotales (ingredientes unPlato) < darlosGramosTotales (ingredientes otroPlato)

--participanteEstrella
participanteEstrella :: Participantes -> Plato
participanteEstrella unosParticipantes = buscarEstrella unosParticipantes

buscarEstrella :: Participantes -> Plato
buscarEstrella unosParticipantes = quienEsMejor.map cocinar $ unosParticipantes

quienEsMejor :: Platos -> Plato
quienEsMejor unosPlatos = foldl esMejorQue platoBase unosPlatos

platoBase :: Plato
platoBase = UnPlato {
    nombrePlato = "Plato Base",
    dificultad = 0,
    ingredientes = []
}

--PARTE D
--platinum 
platoPlatinum :: Plato
platoPlatinum = UnPlato {
    nombrePlato = "Plato Platinum",
    dificultad = 10,
    ingredientes = map armarIngredientesPlatinum [1..]
}

armarIngredientesPlatinum :: Int -> Ingrediente
armarIngredientesPlatinum n = UnIngrediente {
    nombreIngrediente = "Ingrediente " ++ show n,
    gramosNecesarios = n
}

{-
¿Qué sucede si aplicamos cada uno de los trucos modelados en la Parte A al platinum?
endulzar: Se puede porque lo agregas al principio y no necesitas todos los ingredientes
salar: Se puede porque lo agregas al principio y no necesitas todos los ingredientes
darSabor: Se puede porque lo agregas al principio y no necesitas todos los ingredientes
duplicarPorcion: No se puede porque necesitas todos los ingredientes para poder duplicarlos y duplicar la porcion
simplificar: No se puede porque necesitas todos los ingredientes para poder tener la cantidad de componentes necesitas todos los ingredientes 
-}

{-
¿Cuáles de las preguntas de la Parte A (es Vegano, esSinTacc, etc.) se pueden responder sobre el platinum?
esVegano: No porque usa un any y hay posibilidades de que se cuelgue por no encontrar un elemento no Vegano
esSinTacc: No porque usa un any y hay posibilidades de que se cuelgue por no encontrar un elemento no apto celiaco
esComplejo: No porque usa length 
noAptoHipertension: No poque usa sum y nunca va a terminar de sumar. Ademas usa any y hay posibilidades de que se cuelgue por no encontrar un elemento Sal
-}

{-
¿Se puede saber si el platinum es mejor que otro plato?
No porque nunca va a poder sumar la suma total de los pesos de sus componentes
-}