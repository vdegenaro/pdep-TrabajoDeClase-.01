
module Library where
import PdePreludat

--1 
data Paquete = UnPaquete{
    destinatario :: String,
    peso :: Number,
    delicadeza :: Number,
    esUrgente :: Bool 
} deriving (Show,Eq)

peluche :: Paquete
peluche = UnPaquete{
    destinatario = "Ket",
    peso = 1,
    delicadeza = 3,
    esUrgente = True 
}

pintura :: Paquete
pintura = UnPaquete{
    destinatario = "Ursula",
    peso = 4,
    delicadeza = 9,
    esUrgente = False 
}

torta :: Paquete
torta = UnPaquete{
    destinatario = "Osono",
    peso = 2,
    delicadeza = 6,
    esUrgente = False  
}

--2 
type Magia = Number 
type Vuelo = [Paquete]

llevables :: Magia -> Vuelo -> Vuelo 
llevables magia vuelo = filter (protegible magia) vuelo

protegible ::  Magia -> Paquete -> Bool 
protegible magia paquete = delicadeza paquete < magia 

--3 
data Clima = Llueve | Nieva | Soleado

recargo :: Clima -> Magia -> Paquete -> Number 
recargo clima magia paquete = (peso paquete) * magia + factorClimatico clima

factorClimatico :: Clima -> Number 
factorClimatico Llueve = 30 
factorClimatico Nieva = 50 
factorClimatico Soleado = 0 

--4 
traeBuenaSuerte :: Vuelo -> Bool 
traeBuenaSuerte = all esAfortunado 

esAfortunado :: Paquete -> Bool 
esAfortunado = even.length.destinatario

--5 

esAccesible :: Paquete -> Bool 
esAccesible = (<50).(recargo Llueve 10)

--6 
dificilesDeManiobrar :: Vuelo -> Vuelo 
dificilesDeManiobrar = filter (\x -> peso x > (delicadeza x)/2)

--7 
type Hechizo = Paquete -> Paquete 

alivianar :: Hechizo 
alivianar paquete = paquete {peso = max 0 (peso paquete - 2)}

reforzar :: Number -> Hechizo 
reforzar reduccion paquete = paquete {delicadeza = delicadeza paquete - reduccion}

hechizoDePaciencia :: Hechizo
hechizoDePaciencia paquete = paquete {esUrgente = False}

--8
type Catalogo = [Hechizo]

catalogoDeKiki :: Catalogo
catalogoDeKiki = [alivianar,hechizoDePaciencia]

catalogoPotente :: Catalogo 
catalogoPotente = [alivianar,reforzar 3,reforzar 10]

--9 
simularHechizos :: Paquete -> Catalogo -> [Paquete]
simularHechizos paquete = map (\f -> f paquete)