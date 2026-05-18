
# Ikerketa Operatiboa
# 9. Laboratorio-saioa: Algoritmo Genetikoak

# 1. `metaheuR` paketearen instalazioa 

getwd()
setwd("/Users/jontx/OneDrive/Escritorio/INFO/2nd/2nd/IO")  # idatzi zurea
# install.packages("ggplot2", dependencies=TRUE) # Denbora behar du... Minutuak...
# install.packages("metaheuR_0.7.tar.gz", repos = NULL, type="source") # Berehala instalatzen da
library(metaheuR)
# install.packages("igraph")
library(igraph)

# 2. Gelategiko antolakuntza
rm(list=ls())
# Grafoaren erpin kopurua definitu
# IDATZI HEMEN (kode-lerro 1)

erpinKop <- 50

# Sortu ausaz grafoa
help("random.graph.game", package="igraph")
# IDATZI HEMEN (kode-lerro 1)

grafoa <- random.graph.game(erpinKop, p.or.m = 0.1)

# Sortu problemaren objektua
# IDATZI HEMEN (kode-lerro 1)

gcp.obj <- graphColoringProblem(grafoa)

## Soluzioak adierazteko kodeketa aproposa aukeratu
# Ausaz soluzio bat sortu factor() funtzioa erabiliz
# IDATZI HEMEN

l <- paste("l", 1:erpinKop, sep = "")
solAusaz <- factor(sample(l[1:erpinKop],erpinKop, replace = T), levels = l)

# Soluzioa bideragarria den aztertu, eta beharrezko denean, hau zuzendu
# IDATZI HEMEN

solAusaz <- gcp.obj$correct(solAusaz)



# Soluzioa ebaluatu eta emaitza pantailaratu
# IDATZI HEMEN

emaAusaz <- gcp.obj$evaluate(solAusaz)
gcp.obj$plot(solAusaz)         


# Sortutako soluzioa bistaratu
# IDATZI HEMEN





### Galderak:
# * `metaheuR` paketean dauden problema ezagunen artean, zein erabili duzu problema hau definitzeko?
#   
#   [IDATZI HEMEN] 
# 
#####   Graph Coloring Problem erabiliko dut
# 
# 
# 
# 
# 
# 
# * Zein da soluzioak adierazteko kodeketarik aproposena?
#   
#   [IDATZI HEMEN] 
# 
#####   Kodeketa aproposena kategorikoa da.
# 
# 
# 
# 
# 
# 
# * Nola jakin daiteke soluzio bakoitza bideragarria den?
#   
#   [IDATZI HEMEN] 
# 
#####   gcp.obj$valid(soluzioa) eginez jakin daiteke.
# 
# 
# 
# 
# 
# 


## 3. Algoritmo Genetikoak
### Populazioaren hasieraketa
# IDATZI HEMEN

n <- 50

popu50 <- list()

l <- paste("ir", 1:n, sep = "")


for (i in 1:n) {
  
  solAusazPopu <- factor(sample(l[1:n], n, replace = T), levels = l)
  solAusazPopu <- gcp.obj$correct(solAusazPopu)
  popu50 <- append(popu50, list(solAusazPopu))
  
}


### Gurutzaketa edo birkonbinaketa
# Sortu ausaz bi soluzio bideragarri
# IDATZI HEMEN

sol1Popu <- popu50[[1]]
sol2Popu <- popu50[[2]]

# Erabili 4-point crossover gurutzaketa eta erakutsi lortutako soluzio semeak
# IDATZI HEMEN

semeak_sol1sol2_k4 <- kPointCrossover(sol.1 = sol1Popu, sol.2 = sol2Popu, k = 4)


# Beharrezkoa bada zuzendu soluzioak bideragarriak izateko
# IDATZI HEMEN

for (i in 1:length(semeak_sol1sol2_k4)) {
  semeak_sol1sol2_k4[[i]] <- gcp.obj$correct(semeak_sol1sol2_k4[[1]])
}


# Erabili Uniform Crossover gurutzaketa eta erakutsi lortutako soluzio semeak
# IDATZI HEMEN

semeak_sol1sol2_uni <- kPointCrossover(sol.1 = sol1Popu, sol.2 = sol2Popu, k = n-1)



# Beharrezkoa bada zuzendu soluzioak bideragarriak izateko
# IDATZI HEMEN

for (i in 1:length(semeak_sol1sol2_uni)) {
  semeak_sol1sol2_uni[[i]] <- gcp.obj$correct(semeak_sol1sol2_uni[[i]])
}


### Galderak
# * Zein da problema honentzako erabilitako *gurutzaketa-operadorea*?
#   
#   [IDATZI HEMEN] 
# 
#####   kPointCrossover erabiltzen da
# 
# 
# 
# 
# 
# 
# * Nola bermatzen da soluzioen bideragarritasuna? Operadoreak berak ziurtatzen du?
#   
#   [IDATZI HEMEN] 
# 
#####   Bideragarritasun bermatzeko, seme bakoitza berriro zuzendu behar da, operadoreak ez baitu ziurtatzen bideragarritasuna
# 
# 
# 
# 
# 
# 


### Mutazioa
# Aukeratu gurutzaketa-operadorearekin lortutako soluzio berrietako (semeetako) bat.
# IDATZI HEMEN

solSeme <- semeak_sol1sol2_uni[[1]] 

# Mutazio-operadore eragilea erabili (factorMutation funtzioaren laguntza begiratu)
# IDATZI HEMEN

mutSeme <- factorMutation(solSeme, 0.05)



# Egiaztatu lortutako soluzioak bideragarriak diren. Beharrezkoa denean, hauek zuzendu.
# IDATZI HEMEN


mutSeme <- gcp.obj$correct(mutSeme)

### Galderak
# * Zein mutazio-operadore erabili duzu? Bideragarritasuna bermatzen du operadore honek?
#   
#   [IDATZI HEMEN] 
# 
#####   factorMutation erabili dut, baina ez du bideragarritasuna bermatzen. Hortaz, soluzioa mutatzioa egin ondoren
#####   zuzendu egin dut. 
# 
# 
# 
# 
# 
# 


### Hautespena (aukeraketa), Gelditze-irizpideak eta beste ezarpen batzuk
# Sortu Algoritmo Genetikoaren parametroen zerrenda
# IDATZI HEMEN


args <- list()

args$evaluate <- gcp.obj$evaluate
args$initial.population <- popu50
args$selectSubpopulation <- elitistSelection
args$selection.ratio <- 0.5
args$selectCross <- tournamentSelection
args$cross <- kPointCrossover
args$k <- 2
args$mutate <- factorMutation
args$mut.ratio <- 0.05
args$mutation.rate <- 0.1
args$do.log <- T
args$verbose <- T
args$non.valid <- "correct"
args$valid <- gcp.obj$valid
args$correct <- gcp.obj$correct
args$resources <- cResource(evaluations = 5*n^2)


BGA <- do.call(basicGeneticAlgorithm, args)


solBGA <- BGA@solution[[1]]
emaBGA <- BGA@evaluation
gcp.obj$plot(solBGA)



#### Galderak
# * Zein da orain arteko soluziorik onena? Zein da bere balioa? 
#   
#   [IDATZI HEMEN] 
# 
#####   Lortu dudan emaitza 14 da, tournament selection erabiliz
# 
# 
# 
# 
# 
# 
# * Zein da populazioko soluzioen batez besteko kalitatea? Uste duzu ebaluazio 
# kopuru gehiago emanda algoritmoak emaitza hobeak lortuko lituzkeela?
#   
#   [IDATZI HEMEN] 
# 
#####   Ebaluazio kopurua handitzean soluzioa ez da hobetuko.
# 
# 
# 
# 
# 
# 


# Hurrengo kodea exekutatu algoritmo genetikoaren konbergentzia ikusteko.
plotProgress(list("Populazioa"=BGA), size=1.1) + labs(y="Batezbesteko fitness-a") + aes(linetype=Group)


## Bigarren algoritmo genetiko bat inplementatu. Nahi duzun guztia alda dezakezu emaitza hobeak lortzeko.
# Aldaketak egin algoritmo genetikoaren parametroetan
# IDATZI HEMEN

















# Algoritmo genetiko berria inplementatu ondoren, exekutatu beheko kodea lehen algoritmo genetikoaren 
# garapena ikusi eta bigarrenarekin alderatzeko.
plotProgress(list("First Population"=bga.small, "Second Population"=bga.big), size=1.1) + labs(y="Average fitness") + aes(linetype=Group)


#### Galderak
# * Konparatu algoritmo bakoitzaren konbergentzia. Kasu bakoitzean ikusten dena deskribatu.
#   
#   [IDATZI HEMEN] 
# 
# 
# 
# 
# 
# 
# 
# 
# * Zergatik ikusten dira forma desberdinak? Zerk eragin du portaera aldatzea?
#   
#   [IDATZI HEMEN] 
# 
# 
# 
# 
# 
# 
# 
# 