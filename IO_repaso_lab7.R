# Ikerketa Operatiboa 
# 7. Laboratorio-saioa: Optimizazio Heuristikoa `metaheuR` erabiliz
# (TSP problema)

# 1. `metaheuR` paketearen instalazioa

getwd()
setwd("/Users/jontx/OneDrive/Escritorio/INFO/2nd/2nd/IO")  # idatzi zurea
# install.packages("ggplot2", dependencies=TRUE) # Denbora behar du... Minutuak...
# install.packages("metaheuR_0.7.tar.gz", repos = NULL, type="source") # Berehala instalatzen da
library(metaheuR)
# install.packages("igraph")
library(igraph)

# Paketea instalatu eta kargatu ondoren, RStudioren "Paketeak" atalera joan eta 
# `metaheuR` paketearen izenaren gainean klik egin dezakezu, bertan definitutako 
# funtzio guztien laguntza-orriak ikusteko.


#-----------------------------------
# 2. Saltzailearen problema (TSP, Travelling Salesperson Problem)

## Problemaren definizioa RStudio-n

rm(list=ls())
# Matrize objektua sortu n=20 hiriko distantzien matrize baterako
cost.matrix <- matrix(c(0, 85, 72,  7, 49, 46, 87, 58, 17, 68, 27, 21,  6, 67, 26, 82, 44, 35,  3, 62,
                        85,  0,  8, 51,  1, 91, 39, 87, 72, 45, 96,  7, 87, 68, 33,  3, 21, 90, 45, 47,
                        72,  8,  0, 25, 30, 43, 97, 33, 35, 61, 42, 36, 43,  7, 84,  6,  0,  0, 48, 62,
                        7, 51, 25,  0, 59, 29, 94, 82, 29,  3,  3, 51, 67, 39, 15, 66, 42, 23, 62, 62,
                        49,  1, 30, 59,  0, 28, 76, 66, 82, 98, 35, 15, 17, 77, 44, 26, 76, 86, 60, 62,
                        46, 91, 43, 29, 28,  0, 62, 83, 91, 57, 62, 36,  2,  2, 43, 65, 37, 49, 61,  5,
                        87, 39, 97, 94, 76, 62,  0, 34, 53, 96, 82, 48, 28, 31, 75,  1, 95,  7, 92, 69,
                        58, 87, 33, 82, 66, 83, 34,  0, 62, 32, 97,  5, 39, 50, 82, 93, 71, 35, 14, 20,
                        17, 72, 35, 29, 82, 91, 53, 62,  0, 74, 49, 50, 37, 79, 19, 51, 70, 42, 26, 79,
                        68, 45, 61,  3, 98, 57, 96, 32, 74,  0, 98, 60, 35,  9, 96, 70, 21, 37, 37, 67,
                        27, 96, 42,  3, 35, 62, 82, 97, 49, 98,  0, 93, 93, 39,  2, 52, 26, 90, 26,  1,
                        21,  7, 36, 51, 15, 36, 48,  5, 50, 60, 93,  0, 68, 93,  7, 94, 19, 54, 37,  0,
                        6, 87, 43, 67, 17,  2, 28, 39, 37, 35, 93, 68,  0, 20, 12, 11, 66, 84, 80,  1,
                        67, 68,  7, 39, 77,  2, 31, 50, 79,  9, 39, 93, 20,  0, 55,  9, 21, 12, 65,  7,
                        26, 33, 84, 15, 44, 43, 75, 82, 19, 96,  2,  7, 12, 55,  0, 17, 51, 84, 87,  2,
                        82,  3,  6, 66, 26, 65,  1, 93, 51, 70, 52, 94, 11,  9, 17,  0, 27, 82, 71, 71,
                        44, 21,  0, 42, 76, 37, 95, 71, 70, 21, 26, 19, 66, 21, 51, 27,  0, 40, 93, 27,
                        35, 90,  0, 23, 86, 49,  7, 35, 42, 37, 90, 54, 84, 12, 84, 82, 40,  0, 93, 92,
                        3, 45, 48, 62, 60, 61, 92, 14, 26, 37, 26, 37, 80, 65, 87, 71, 93, 93,  0, 34,
                        62, 47, 62, 62, 62,  5, 69, 20, 79, 67,  1,  0,  1,  7,  2, 71, 27, 92, 34,  0),
                      nrow=20, byrow=TRUE)

city.names<-c("C1","C2","C3","C4","C5","C6","C7","C8","C9","C10","C11","C12","C13",
              "C14","C15","C16","C17","C18","C19","C20")
colnames(cost.matrix)<-city.names
rownames(cost.matrix)<-city.names
cost.matrix
hiriKop <- 20

#----------------------------------
# 3. Optimizazio Heuristikorako elementuen definizioa

## Galderak:

# * "Swap" eragileak osotasuna (integritatea) bermatzen du? Eta, konexutasuna 
# (connectivity)?
# IDATZI HEMEN 

#####   Spaw egitean osotasuna bermatzen da permutazioan erpin guztiak agertzen direlako eta erpin guztietatik pasatzen denez
#####   konexutasuna ere bermatzen da.







# * 20 hiriko TSP problema batean, zenbat soluzio daude bilaketa-espazioan?
# IDATZI HEMEN 

#####   20 hiri izanik 20! soluzio posible daude, hau da, permutazioa.








# * "Swap" eragilearen bidez kalkulatutako auzokideak (neighbor solution) antzekoak 
# al dira?
# IDATZI HEMEN 

#####   Swap eragilearekin auzokideak kalkulatzean antzekoak dira, soluzio batetik bestera ez delako aldaketa handirik egin









#------------------------------------
# 4. Problemaren ebazpena metaheuR erabiliz

help("tspProblem", package="metaheuR")

# TSP objektua sortu
# IDATZI HEMEN (kode-lerro 1)

tsp.obj <- tspProblem(cost.matrix)

# Sortu ausaz bi soluzio
# IDATZI HEMEN (2 kode-lerro)

solAusaz1 <- randomPermutation(tsp.obj$size)
solAusaz2 <- randomPermutation(tsp.obj$size)



# Sortu (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20) permutazioa
# IDATZI HEMEN (kode-lerro 1)


id <- identityPermutation(tsp.obj$size)



# Kalkulatu hiru soluzioen kostua
# IDATZI HEMEN (3 kode-lerro)


emaAusaz1 <- tsp.obj$evaluate(solAusaz1)
emaAusaz2 <- tsp.obj$evaluate(solAusaz2)
emaId <- tsp.obj$evaluate(id)

# Begiratu ebaluaziorako funtzioaren kodea
# IDATZI HEMEN (kode-lerro 1)


tsp.obj$evaluate




# ## Galderak:
# * Zein bi soluzio sortu dira ausaz? Zein dira hiru soluzioen kostuak? Zein da onena?
# IDATZI HEMEN 


#####   solAusaz1 eta solAusaz2 sortu dira. emaAusaz1 = 873, solAusaz2 = 836 eta emaId = 1044, non onena solAusaz2 den.

#-------------------------------------------

# 5. Algoritmo eraikitzaileak ("Greedy" edo "Irenskorrak")

# Ebatzi TSP problema algoritmo eraikitzaile bat erabiliz
# Erakutsi aurkitutako soluzio hurbila eta kalkulatu haren kostua
# IDATZI HEMEN (3 kode-lerro)

solGreedy <- tspGreedy(cost.matrix)
emaGreedy <- tsp.obj$evaluate(solGreedy)




# Begiratu funtzioaren inplementazioa
# IDATZI HEMEN (kode-lerro 1)

tspGreedy


# Begiratu RStudio-ren laguntza-orria greedySelector funtzioari buruz
# IDATZI HEMEN (kode-lerro 1)


?greedySelector


## Galderak:
# * Zein da algoritmo irenskorrak aurkitutako hurbilketa-soluzioa? Zein hiritan hasten da
# ibilbidea?
# IDATZI HEMEN 

#####   solGreedy aurkitu du, 17 hiritik hasten da ibilbidea eta ondoren 3 hirira doa. Kostua = emaGreedy = 214



# * Exekuta ezazu algoritmo irenskorra behin eta berriz. Soluzio bera lortzen duzu beti? 
# Zergatik? Begira ezazu funtzioaren inplementazioa arrazoia ulertzeko.
# IDATZI HEMEN 


#####   Beti emaitza berdina lortzen da, funtzio determinista delako




# * Algoritmo irenskorrak aurkitutako soluzioa aurreko atalean aztertu ditugun hirurak 
# baino hobea da? Optimoa dela esan dezakegu?
# IDATZI HEMEN 

#####   Aurreko ataleko soluzioak baino hobea da, baina ezin dezakegu esan optimoa dela.


#   * `metaheuR` paketean bada algoritmo irenskorrekin erlazionatutako beste funtzio 
# interesgarri bat: `greedySelector`. Begira ezazu RStudio-ren laguntza-orrietan ea 
# zer dioen funtzio horri buruz. 



#-----------------------------------------------

# 6. Bilaketa lokala

# IDATZI HEMEN (2 kode-lerro)

iniSol <- randomPermutation(hiriKop)

args <- list()
args$evaluate <- tsp.obj$evaluate
args$initial.solution <- iniSol
args$neighborhood <- swapNeighborhood(iniSol)
args$selector <- greedySelector
args$do.log <- T
args$verbose <- T
args$resources <- cResource(evaluation = 1000)

BLS <- do.call(basicLocalSearch,args)

# Erakutsi soluzioa eta helburuaren balioa 
# IDATZI HEMEN (2-3 kode-lerro)


solBLS <- BLS@solution
emaBLS <- BLS@evaluation





## Galderak:
# * Bidaiariaren probleman zer dira "non valid" edo balio ez duten soluzioak?
# IDATZI HEMEN 

 
#####   Bidaiariaren probleman balio ez duten soluzioak permutazioak ez direnak dira, esaterako hiri bat behin baino gehiago ateratzen bada,
#####   baina hau R-en ez da gertatzen




# * Bilaketa lokalerako algoritmoarekin aurkitutako soluzioa aurreko ataletan 
# aztertutakoak baino hobea da?  
# IDATZI HEMEN 


#####   aurkitutako soluzioa ez da emaGreedy baino hobea emaGreedy=214 < emaBLS=539


#   * Bilaketarekin segi eta soluzio hobe bat aurkitzea posiblea da? Edo, aurkitu den 
# soluzioa optimo globala da? 
# IDATZI HEMEN 

#####   Ez da soluzio hobea aurkituko, bilaketa ez da gelditu egindako ebaluazio kopuruarengatik, baizik eta soluzio hobea aurkitzen
#####   ez zuelako, soluzio horretan trabatu da.




# * Alda ezazu hasierako soluzioa eta abia ezazu berriz bilaketa lokalerako algoritmoa. 
# Aurreko ataletan lortutako soluzioren bat erabil dezakezu hasierako soluzio moduan, 
# adibidez. Soluzio berberera iristen da algoritmoa? Zergatik?
# IDATZI HEMEN 

args2 <- list()
args2$evaluate <- tsp.obj$evaluate
args2$initial.solution <- solAusaz1
args2$neighborhood <- swapNeighborhood(solAusaz1)
args2$selector <- greedySelector
args2$do.log <- T
args2$verbose <- T
args2$resources <- cResource(evaluation = 1000)


BLS2 <- do.call(basicLocalSearch,args2)

solBLS2 <- BLS2@solution
emaBLS2 <- BLS2@evaluation


#####   Hasierako soluzioa aldatuz gero, bilaketa lokala egiterakoan soluzioa aldatu egin da. Hau ematen da, horain ingurunue
#####   desberdina delako eta beraz beste soluzio batzuk tartatuko dituelako.