module Library where
import PdePreludat
import Data.Int (Int)

data Participante=UnParticipante{
    nombre::String,
    platoEspecial::Plato,
    trucosCocina::[Plato -> Plato]
}

data Plato=UnPlato{
    dificultad::Number,
    componentes::[(String,Number)]
}deriving Show
--Trucos


modificarUnIngrediente :: String->Number->(String, Number)->(String, Number)
modificarUnIngrediente ingredienteBuscado gramos (nombre, cantidadActual)
    | nombre == ingredienteBuscado = (nombre, cantidadActual + gramos)
    | otherwise                    = (nombre, cantidadActual)


endulzar :: Number -> Plato -> Plato
endulzar gramos plato = plato { 
    componentes = map (modificarUnIngrediente "azucar" gramos) (componentes plato) 
}

salar:: Number->Plato->Plato
salar gramos plato=plato{componentes=map(modificarUnIngrediente "sal" gramos) (componentes plato) }

darSabor:: Number->Number->Plato->Plato
darSabor sal azucar plato=salar sal(endulzar azucar plato)

duplicarPorcion:: Plato->Plato
duplicarPorcion plato = plato {
    componentes = map (\(ing, cant) -> (ing, cant * 2)) (componentes plato)
}

reducirDificultad:: Plato->Plato
reducirDificultad plato=plato {dificultad=5}

quitarComponentes:: Plato->Plato
quitarComponentes plato = plato {
    componentes = filter ((>= 10) . snd) (componentes plato)
}



simplificar :: Plato -> Plato
simplificar plato

    | esComplejo plato = reducirDificultad (quitarComponentes plato)
    | otherwise        = plato


esVegano:: Plato->Bool
esVegano plato= all (`notElem` ["carne", "huevos", "leche", "queso", "yogur"]) (map fst (componentes plato))

esSinTacc:: Plato->Bool
esSinTacc plato=all (`notElem` ["harina"]) (map fst (componentes plato))

esComplejo:: Plato->Bool
esComplejo plato=dificultad plato>7 && length(componentes plato)>5

esSal :: (String, Number) -> Bool
esSal (nombre, _) = nombre == "sal"

-- noAptoHipertension paso a paso
noAptoHipertension :: Plato -> Bool
noAptoHipertension plato = sum (map snd (filter esSal (componentes plato))) > 2

pepe_roncinno=UnParticipante{
    nombre="Pepe Ronccino",
    platoEspecial=platoPiloto,
    trucosCocina=[darSabor 2 5,simplificar,duplicarPorcion]
}
platoPiloto=UnPlato{
    dificultad=8,
    componentes=[("Sal",3)]
}

cocinar :: Participante -> Plato
cocinar participante = foldr ($) (platoEspecial participante) (trucosCocina participante)

pesoTotal:: Plato->Number
pesoTotal plato= sum (map snd (componentes plato))

esMejorQue:: Plato->Plato->Bool
esMejorQue plato1 plato2= dificultad plato1>dificultad plato2 && pesoTotal plato1 < pesoTotal plato2

mejorParticipante :: Participante -> Participante -> Participante
mejorParticipante cocinero1 cocinero2 


    | esMejorQue (cocinar cocinero1) (cocinar cocinero2) = cocinero1
    | otherwise                                          = cocinero2

-- participanteEstrella usando Orden Superior (foldl1)
participanteEstrella :: [Participante] -> Participante
participanteEstrella participantes = foldl1 mejorParticipante participantes