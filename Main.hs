data Personaje = UnPersonaje {
    nombre :: String,
    trucosDeCocina :: [String],
    plato :: ElPlato
} deriving (Show,Eq)

data ElPlato = UnPlato {
    dificultad :: Int,
    componentes :: [Componente]
} deriving (Show,Eq)

data Componente = UnComponente {
    ingrediente :: String,
    peso        :: Float
} deriving (Show, Eq)

--inicializaciones para probar funciones
lemonPie :: ElPlato
lemonPie = UnPlato 3 [UnComponente "harina" 200, UnComponente "limon" 80, UnComponente "huevo"  60]

tostado :: ElPlato
tostado = UnPlato 8 [UnComponente "sal" 200, UnComponente "pan" 80, UnComponente "jamon"  60]

--funciones auxiliares
type Platos = Float -> ElPlato -> ElPlato

agregarComponente :: String -> Platos
agregarComponente producto cantidad unplato= unplato {
    componentes = componentes unplato ++ [UnComponente producto cantidad]
}

salarYEndulzar :: Float -> Platos
salarYEndulzar gramosDeSal gramosDeAzucar unplato = endulzar gramosDeAzucar (salar gramosDeSal unplato)

duplicarPeso :: Componente -> Componente
duplicarPeso (UnComponente ingrediente peso) = UnComponente ingrediente ((*2) peso) 

cantidadDeComponentes :: ElPlato -> Int
cantidadDeComponentes (UnPlato dificultad componentes) = length (componentes) 

simplificarplato :: ElPlato -> ElPlato
simplificarplato (UnPlato dificultad componentes) = UnPlato 5 (filter borrarcomponentes componentes)

borrarcomponentes :: Componente -> Bool
borrarcomponentes (UnComponente ingrediente peso) = peso > 10 

llevaXIngrediente :: [Componente] -> [String] -> Float -> Bool
llevaXIngrediente listacomponentes listaingredientes cantidadmaxima =  any (comparar listaingredientes cantidadmaxima) listacomponentes 

comparar :: [String] -> Float -> Componente -> Bool
comparar listadeingredientes cantidadmaxima (UnComponente ingrediente peso )  = any (==ingrediente) listadeingredientes && peso > cantidadmaxima

noEsApto :: [Componente] -> [String] -> Float -> Bool
noEsApto listacomponentes listaingredientes cantidadmaxima= not (llevaXIngrediente listacomponentes listaingredientes cantidadmaxima)


--funciones principales
endulzar :: Platos
endulzar  gramos unplato = agregarComponente "azucar" gramos unplato

salar :: Platos
salar gramos unplato = agregarComponente "sal" gramos unplato

darSabor :: Float -> Platos
darSabor gramosDeSal gramosDeAzucar unplato =  salarYEndulzar gramosDeSal gramosDeAzucar unplato

duplicarPorcion :: ElPlato -> ElPlato
duplicarPorcion (UnPlato dificultad componentes) = UnPlato dificultad (map duplicarPeso componentes)

simplificar :: ElPlato -> ElPlato 
simplificar unplato 
    |(cantidadDeComponentes unplato)> 5 && (dificultad unplato) > 7 = simplificarplato unplato 
    |otherwise = id unplato

--Lo que nos interesa saber de los platos
type Tipos = ElPlato -> Bool

esVegano :: Tipos
esVegano (UnPlato _ componentes)  = noEsApto componentes ["carne","huevo","alimentos lacteos"] 0

esSinTacc :: Tipos 
esSinTacc (UnPlato _ componentes)  = noEsApto componentes ["harina"] 0

esComplejo :: Tipos
esComplejo (UnPlato dificultad componentes) = (cantidadDeComponentes (UnPlato dificultad componentes)) > 5 && dificultad > 7

noAptoHipertension :: Tipos 
noAptoHipertension (UnPlato _ componentes)  =  llevaXIngrediente componentes ["sal"] 2

--PARTE B
pepe :: Personaje
pepe = UnPersonaje "Pepe Ronccino" ["darle sabor a un plato", "simplificarlo", "duplicar porcion"] platopepe

platopepe :: ElPlato
platopepe = UnPlato 10 [UnComponente "papa" 10,UnComponente "sal" 20, UnComponente "carne" 80, UnComponente "huevo"  60,UnComponente "harina" 200, UnComponente "limon" 80]