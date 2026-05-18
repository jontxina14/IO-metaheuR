
# Ikerketa Operatiboa 
# 8. Laboratorio-saioa: Optimizazio Heuristikoa `metaheuR` erabiliz 
# (Bilaketa lokala ingurune desberdinetarako)
# (Problema: Kirol-eguna Informatika Fakultatean)


# 1. `metaheuR` paketearen instalazioa 

getwd()
setwd("/Users/jontx/OneDrive/Escritorio/INFO/2nd/2nd/IO")  # idatzi zurea
# install.packages("ggplot2", dependencies=TRUE) # Denbora behar du... Minutuak...
# install.packages("metaheuR_0.7.tar.gz", repos = NULL, type="source") # Berehala instalatzen da
library(metaheuR)
# install.packages("igraph")
library(igraph)

# 2. Kirol-eguna informatika fakultatean

## Problemaren definizioa RStudio-n

rm(list=ls())
# Grafoaren erpin kopurua definitu
# IDATZI HEMEN (kode-lerro 1)

erpinKop <- 30


# Sortu ausaz grafoa
help("random.graph.game", package="igraph")
# IDATZI HEMEN (kode-lerro 1)

grafoa <- random.graph.game(erpinKop, p.or.m = 0.05)

# Sortu problemaren objektua
# IDATZI HEMEN (kode-lerro 1)


mis.obj <- misProblem(grafoa)


# Zein kiroletako partidak jokatuko diren adierazten...

# Soluzioa: partida guztiak jokatzea. Sortu soluzioa, ebaluatu eta marraztu
# IDATZI HEMEN (3 kode-lerro)


solGuztiak <- c(rep(T,erpinKop))
emaGuztiak <- mis.obj$evaluate(solGuztiak)
mis.obj$plot(solGuztiak)


# Soluzioa: lehen 15 kiroletako partidak jokatu, besteak ez. 
# Sortu soluzioa, ebaluatu eta marraztu
# IDATZI HEMEN (3 kode-lerro)


sol15 <- c(rep(T,15),rep(FALSE,erpinKop-15))
emaSol15 <- mis.obj$evaluate(sol15)
mis.obj$plot(sol15)

# Soluzioa: ausaz aukeratu zein partidu jokatuko diren. 
# Sortu soluzioa, ebaluatu eta marraztu
# IDATZI HEMEN (3 kode-lerro)

solAusaz <- sample(c(T,F), erpinKop, replace = T)
emaSolAusaz <- mis.obj$evaluate(solAusaz)
mis.obj$plot(solAusaz)



## Galderak:
# * Zein da soluzioak adierazteko kodeketarik aproposena?
#   
#   [IDATZI HEMEN] 
# 
#####   Bektore bitarrak dira, hemen RStudion TRUE, FALSE bektoreak.   
# 
# 
# 
# 
# 
# 
# 
# * Aukeratu duzun kodeketa horrekin, zenbat soluzio daude bilaketa-espazioan? Nola jakin daiteke soluzio horietako bakoitza bideragarria den?
#   
#   [IDATZI HEMEN] 
# 
#####   2^n soluzio daude, hau da, 30^2. Bideragarria izateko soluzioko erpinen artean ezin da loturarik egon.
# 
# 
# 
# 



# Ikasle batek aldiberean ezin ditu 2 partida jokatu...

# Soluzioa: ausaz aukeratu zein partida jokatuko diren. 
# Egiaztatu soluzioaren bideragarritasuna eta zuzendu
# Ondoren, egiaztatu zuzendutakoaren bideragarritasuna eta ebaluatu 
# IDATZI HEMEN (4 kode-lerro)


solAusaz <- mis.obj$correct(solAusaz)

mis.obj$evaluate(solAusaz)
mis.obj$valid(solAusaz)
mis.obj$plot(solAusaz)



### Galderak

# * Konpara itzazu ausaz sortutako soluzioa eta zuzendu ondoren lortu duzuna. 
# 
# 1) Ausaz sortutako soluzioa. Zein kiroletako partidak jokatzea proposatzen da? 
#   
#   [IDATZI HEMEN] (soluzioa eta jokatzea proposatzen diren partidak zein diren)
# 
#####   which(solAusaz) egitean ateratzen diren kirolak, horiek baitira bektorean TRUE balioa dutenak
# 
# 
# 
# 
# 2) Zuzendutako soluzioa. Zein kiroletako partidak jokatuko dira? Zenbat dira?
#   
#   [IDATZI HEMEN] (soluzioa, jokatuko diren partidak zein diren, partida kopurua)
#
#####   solAusaz zuzendu ondoren aterazten diren partidak, partida kopurua = emaSolAusaz
# 
# 
# 
# 




# 4. Arratsaldeko 5etan zein partida jokatuko dira? Bilaketa lokala

help("basicLocalSearch", package="metaheuR")
help("flipNeighborhood", package="metaheuR")
help("greedySelector", package="metaheuR")
help("firstImprovementSelector", package="metaheuR")
help("cResource", package="metaheuR")

# Hasiera ezazu bideragarria den soluzio bat ausaz
# IDATZI HEMEN  (2 kode-lerro)


solAusaz





# Sortu soluzio horren ingurunea "bit-flip" edo "irauli" eragilearekin
# IDATZI HEMEN  (Kode-lerro 1)


ingurunea <- flipNeighborhood(solAusaz)



# Auzokidea hautatzeko estrategia: irenskorra
# Abiatu bilaketa lokalerako algoritmoa, baliabideak mugatuz
# Erakutsi soluzioa eta helburuaren balioa 
# IDATZI HEMEN (3-4 kode-lerro)


args <- list()
args$evaluate <- mis.obj$evaluate
args$initial.solution <- solAusaz
args$neighborhood <- ingurunea
args$selector <- greedySelector
args$do.log <- T
args$verbose <- T
args$non.valid <- "correct"
args$valid <- mis.obj$valid
args$correct <- mis.obj$correct
args$resources <- cResource(time = 10, evaluations = 100*erpinKop^2, iterations = 100*erpinKop)


BLSGreedy <- do.call(basicLocalSearch,args)
solBLSGreedy <- BLSGreedy@solution
emaBLSGreedy <- BLSGreedy@evaluation
mis.obj$plot(solBLSGreedy)


# Auzokidea hautatzeko estrategia: hobetzen duen lehena
# Abiatu bilaketa lokalerako algoritmoa, baliabideak mugatuz
# Erakutsi soluzioa eta helburuaren balioa 
# IDATZI HEMEN (3-4 kode-lerro)


args2 <- list()
args2$evaluate <- mis.obj$evaluate
args2$initial.solution <- solAusaz
args2$neighborhood <- ingurunea
args2$selector <- firstImprovementSelector
args2$do.log <- T
args2$verbose <- T
args2$non.valid <- "correct"
args2$valid <- mis.obj$valid
args2$correct <- mis.obj$correct
args2$resources <- cResource(time = 10, evaluations = 100*erpinKop^2, iterations = 100*erpinKop)


BLSFisrt <- do.call(basicLocalSearch,args2)
solBLSFisrt <- BLSFisrt@solution
emaBLSFisrt <- BLSFisrt@evaluation
mis.obj$plot(solBLSFisrt)






## Galderak:
# * Azal ezazu zertarako diren 'non.valid', 'valid' eta 'correct' parametroak, `basicLocalSearch` funtzioaren laguntza-orria aztertuz. 
# 
# [IDATZI HEMEN] 
# 
#####   non.valid: soluzio bat bideragarria ez denean zer egin behar den jakiteko.
#####   valid: soluzio bat bideragarri den ala ez jakiteko
#####   correct: soluzioa bideragarria izatera pasatzeko
# 
# 
# 
# 
# 
# * Inguruneko auzokideak aukeratzeko estrategia desberdinetarako, zein dira lortu dituzun soluzioak? Zein da haien balioa? Konparatu eta esan zein den hoberena (ez ahaztu helburua minimizatzen duela `metaheuR`-ek). 
# 
# [IDATZI HEMEN] 
# 
# 1) Auzokideak aukeratzeko estrategia irenskorra erabiliz:
#   
#####   soluzioa: 1  6  8  9 10 11 12 13 14 15 16 18 19 20 22 23 24 27 28 30 eta emaitza=20
#   
#   
#   
#   
# 
# 2) Hobetzen duen lehen auzokidea aukeratuz:
#   
#####   soluzioa: 1  6  8  9 10 11 12 13 14 15 16 18 19 20 22 23 24 27 28 30 eta emaitza=20
#   
#   
#   
#   
#   
# * Orain, bilaketa-prozesurako baliabideak handitzen saia zaitezke. Emaitza hobeak lortzen ditu?
#   
#   [IDATZI HEMEN] 
# 
#####   Ez dira emaitza hoebak lortuko, baliabideak ez direlako guztiz erabiltzen. Prozesua emaitza hobetu ezin delako
#####   gelditzen da.
# 
# 




# 5.- Optimo lokal kopuruaren estimazioa

k <- 10

# "Hobetzen duen lehen auzokidea" estrategiarekin: firstImprovementSelector
# IDATZI HEMEN (kode-lerroak)

solOpt_First <- list()
emaOpt_First <- list()

for (i in 1:k) {
  
  iniSol <- mis.obj$correct(sample(c(T,F),erpinKop,replace = T))
  
  BLSFisrt10 <- basicLocalSearch(evaluate = mis.obj$evaluate,
                                 initial.solution = iniSol,
                                 neighborhood = flipNeighborhood(iniSol),
                                 selector = firstImprovementSelector,
                                 do.log = TRUE,
                                 verbose = TRUE,
                                 non.valid = "correct",
                                 valid = mis.obj$valid,
                                 correct = mis.obj$correct,
                                 resources = cResource(evaluations = 1000*erpinKop^2))
  
  solOpt_First[[i]] <- BLSFisrt10@solution
  emaOpt_First[[i]] <- BLSFisrt10@evaluation

  
}

OLDiffFirst <- length(unique(emaOpt_First))
estimazioaFirst <- 100*OLDiffFirst/k


# "Estrategia irenskorrarekin": greedySelector
# IDATZI HEMEN (kode-lerroak)

solOpt_Greedy <- list()
emaOpt_Greedy <- list()

for (i in 1:k) {
  
  iniSol <- mis.obj$correct(sample(c(T,F),erpinKop,replace = T))
  
  BLSGreedy10 <- basicLocalSearch(evaluate = mis.obj$evaluate,
                                 initial.solution = iniSol,
                                 neighborhood = flipNeighborhood(iniSol),
                                 selector = greedySelector,
                                 do.log = TRUE,
                                 verbose = TRUE,
                                 non.valid = "correct",
                                 valid = mis.obj$valid,
                                 correct = mis.obj$correct,
                                 resources = cResource(evaluations = 1000*erpinKop^2))
  
  solOpt_Greedy[[i]] <- BLSGreedy10@solution
  emaOpt_Greedy[[i]] <- BLSGreedy10@evaluation
  
  
}

OLDiffGreedy <- length(unique(emaOpt_Greedy))
estimazioaGreedy <- 100*OLDiffGreedy/k




## Galderak:

# * Zein da estimatutako optimo lokal kopurua? Erantzun probatu dituzun bi estrategien kasurako.
# 
# -- Hobetzen duen lehen auzokidea hautatzearen estrategia erabiliz
# 
# [IDATZI HEMEN]
# 
#####   3 emaitza desberdin aurkitu dira, eta estimazioa 30 da 
# 
# 
# 
# 
# 
# -- Estrategia irenskorra erabiliz 
# 
# [IDATZI HEMEN]
# 
#####   4 emaitza desberdin aurkitu dira, eta estimazioa 40 da
# 
# 
# 
# 
# 
# 
# * Zure ustez zein da egokiena kasu honetan?
#   
#   [IDATZI HEMEN]
# 
#####   Kasu honetan greedy erabiliz soluzio desberdin gehiago aurkitzen dira, ingurunea gehigo arakatzen duelako
#####   hobetzen duen lehena erabiliz posible da optimoren bat pasa ez izana, soluzio horretara iristeko bidea aurkitu ez duelako.