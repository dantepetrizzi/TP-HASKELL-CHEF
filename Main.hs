data Personaje = UnPersonaje {
    nombre :: String,
    trucosDeCocina :: [Plato -> Plato],
    plato :: Plato
} 

data Plato = UnPlato {
    dificultad :: Int,
    componentes :: [(String,Int)]
} 

--funciones auxiliares 
agregarComponente :: String -> Platos
agregarComponente producto cantidad unplato = unplato {
    componentes = componentes unplato ++ [(producto,cantidad)]
}

salarYEndulzar :: Int -> Platos
salarYEndulzar gramosDeSal gramosDeAzucar  = endulzar gramosDeAzucar . salar gramosDeSal

cambiarPorcionConFuncion :: (Int -> Int) -> Plato -> Plato
cambiarPorcionConFuncion funcion unPlato = unPlato {
    componentes = map (aplicarFuncionAGramos funcion) (componentes unPlato)
}  

aplicarFuncionAGramos :: (Int -> Int) -> (String,Int) -> (String,Int)
aplicarFuncionAGramos funcion (nombre,gramos) = (nombre,funcion gramos)

simplificarUnPlato :: Plato -> Plato
simplificarUnPlato (UnPlato dificultad componentes) = UnPlato 5 (borrarElementosConMenosDeXGramos 10 componentes)

borrarElementosConMenosDeXGramos :: Int -> [(String,Int)] -> [(String,Int)] 
borrarElementosConMenosDeXGramos gramosMinimos  = filter (analizarMasXGramos gramosMinimos) 

analizarMasXGramos :: Int -> (String,Int)-> Bool
analizarMasXGramos gramosMinimos (nombre,gramos) = gramos >= gramosMinimos

noEsApto ::[(String,Int)] -> [String] -> Int -> Bool
noEsApto listaComponentesPlato listaIngredientesNoPermitidos cantidadmaxima = 
    not (llevaXIngrediente listaComponentesPlato listaIngredientesNoPermitidos cantidadmaxima)

llevaXIngrediente :: [(String,Int)] -> [String] -> Int -> Bool
llevaXIngrediente listaComponentesPlato listaIngredientesNoPermitidos cantidadmaxima = 
    any (matchComponentes listaIngredientesNoPermitidos cantidadmaxima) listaComponentesPlato

matchComponentes :: [String] -> Int -> (String,Int) -> Bool
matchComponentes listaIngredientesNoPermitidos cantidadmaxima (nombre, gramos) = 
    elem nombre listaIngredientesNoPermitidos && gramos >= cantidadmaxima

cantidadDeComponentesMayorAX :: Plato -> Int -> Bool
cantidadDeComponentesMayorAX (UnPlato _ componentes) cantidadMinima = length componentes > cantidadMinima

verSiDificultadEsMayorAX :: Plato -> Int-> Bool
verSiDificultadEsMayorAX (UnPlato dificultad _) numeroAPasar = dificultad > numeroAPasar

menosCantidadDeComponentesp1Sobrep2 :: Plato -> Plato -> Bool
menosCantidadDeComponentesp1Sobrep2 (UnPlato _ componente1) (UnPlato _ componente2) = sum (map snd componente1) < sum (map snd componente2) 

aplicarTrucos :: [Plato -> Plato] -> Plato -> Plato
aplicarTrucos listaTrucosDelCocinero platoDelPersonaje = foldl (\plato truco -> truco plato)
          platoDelPersonaje
          listaTrucosDelCocinero

--funciones principales
type Platos = Int -> Plato -> Plato
--PARTE A
endulzar :: Platos
endulzar = agregarComponente "azucar"

salar :: Platos
salar   = agregarComponente "sal"

darSabor :: Int -> Platos
darSabor  =  salarYEndulzar

duplicarPorcion :: Plato -> Plato
duplicarPorcion = cambiarPorcionConFuncion (*2) 

simplificar :: Plato -> Plato
simplificar unPlato
  | cantidadDeComponentesMayorAX unPlato 5 && verSiDificultadEsMayorAX unPlato 7 = simplificarUnPlato unPlato
  | otherwise = unPlato

--PARTE A.2
type Tipos = Plato -> Bool

esVegano :: Tipos
esVegano (UnPlato _ componentes)  = noEsApto componentes ["carne","huevo","alimentos lacteos"] 0

esSinTacc :: Tipos
esSinTacc (UnPlato _ componentes)  = noEsApto componentes ["harina"] 0

esComplejo :: Tipos
esComplejo unPlato = cantidadDeComponentesMayorAX unPlato 5 && verSiDificultadEsMayorAX unPlato 7

noAptoHipertension :: Tipos
noAptoHipertension (UnPlato _ componentes)  =  llevaXIngrediente componentes ["sal"] 2

--PARTE B
pepe :: Personaje
pepe = UnPersonaje "Pepe Ronccino" [darSabor 2 5,simplificar,duplicarPorcion] platoComplejo

platoComplejo :: Plato
platoComplejo = UnPlato 10 [("sal",5),("carne",250),("papas",100),("jamon",30),("lechuga",15),("cheddar",5)]

--PARTE C
cocinar :: Personaje  -> Plato 
cocinar (UnPersonaje _ trucosDelCocinero platoDelPersonaje)  = aplicarTrucos trucosDelCocinero platoDelPersonaje

esMejorQue :: Plato -> Plato -> Bool
esMejorQue unPlato otroPlato = verSiDificultadEsMayorAX unPlato (dificultad otroPlato) && menosCantidadDeComponentesp1Sobrep2 unPlato otroPlato

elMejorPersonaje :: Personaje -> Personaje -> Personaje
elMejorPersonaje p1 p2
    | esMejorQue (cocinar p1) (cocinar p2) = p1
    | otherwise = p2

participanteEstrella :: [Personaje] -> Personaje
participanteEstrella = foldr1 elMejorPersonaje 

--PARTE D
platinum :: Plato 
platinum = UnPlato 10 listaInfinita 

listaInfinita :: [(String, Int)]
listaInfinita = iterate (\(_, a) -> ("ingrediente" ++ show (a+1), a+1)) ("ingrediente1", 1)





--PARA CHECKEAR
platoPrueba :: Plato
platoPrueba = UnPlato 8 [("sal", 3), ("azucar", 5), ("harina", 50), ("manteca", 30), ("huevo", 2), ("leche", 100)]

platoVegano :: Plato
platoVegano = UnPlato 9 [("arroz", 100), ("zanahoria", 50), ("sal", 1)]

