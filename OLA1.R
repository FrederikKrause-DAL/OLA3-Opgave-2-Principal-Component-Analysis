library("ggplot2")
library("dplyr")

newhomes <- read.csv("https://gist.githubusercontent.com/ayki1000/03cdebe8d2d50a16ef6c2fcd4802c6fd/raw/a2f8319a3277cfb822af5eb0962b8e486818866d/boligsiden.csv",
                     colClasses = "character")

View(newhomes)

#Opgave 1

#Opgave 1.1

subset(newhomes, vej == "tousvej" & vejnr =="106")
subset(newhomes, vej == "egevej" & vejnr =="20")

#Opgave 1.2 
#De to rækker vi har valgt (række 2 og 3 i filen)
newhomes[2:3, ]

#Opgave 1.3 
#Hvor mange NA er der i hver kolonne? 
data.frame(antal_NA = colSums(is.na(newhomes)))

#Opgave 2

#Opgave 2.1 - rens data
nrow(newhomes) #antal rækker før rensning
newhomesny <- newhomes %>% filter(complete.cases(.))
nrow(newhomesny) #antal rækker efter rensning

#Kolonner numeriske
newhomesny <- newhomes %>% filter(complete.cases(.))
newhomesny$pris <- as.numeric(gsub("[^0-9]", "", newhomesny$pris))
newhomesny$størrelse <- as.numeric(gsub("[^0-9]", "", newhomesny$størrelse))
newhomesny$kvmpris <- as.numeric(gsub("[^0-9]", "", newhomesny$kvmpris))
newhomesny$mdudg <- as.numeric(gsub("[^0-9]", "", newhomesny$mdudg))
newhomesny$grund <- as.numeric(gsub("[^0-9]", "", newhomesny$grund))
newhomesny$liggetid <- as.numeric(gsub("[^0-9]", "", newhomesny$liggetid))
newhomesny$værelser <- as.numeric(newhomesny$værelser)
newhomesny$opført <- as.numeric(newhomesny$opført)

#Tekst kolonner gøres til faktorer(kategorier)
newhomesny$vej <- as.factor(newhomesny$vej)
newhomesny$vejnr <- as.factor(newhomesny$vejnr)
newhomesny$postnr <- as.factor(newhomesny$postnr)
newhomesny$by <- as.factor(newhomesny$by)

summary(newhomesny)

#Opgave 2.2

cor(newhomesny$pris, newhomesny$størrelse)

#Opgave 2.3 

#ny variabel: boligens alder
newhomesny$alder <- 2026 - newhomesny$opført

model1 <- lm(kvmpris ~ liggetid, data = newhomesny)
model2 <- lm(kvmpris ~ størrelse, data = newhomesny)
model3 <- lm(kvmpris ~ grund, data = newhomesny)
model4 <- lm(kvmpris ~ værelser, data = newhomesny)
model5 <- lm(kvmpris ~ alder, data = newhomesny)

summary(model1)
summary(model2)
summary(model3)
summary(model4)
summary(model5)


kor_data <- newhomesny[, c("kvmpris",
                           "liggetid",
                           "størrelse",
                           "grund",
                           "værelser",
                           "alder")]
round(cor(kor_data), 3)

#Opgave 3

#Opgave 3.1

#Funtkion som kaster 25.000 terninger og beregner andelen som bliver fem.

Femere <- function() {
  Terninger25000 <- sample(1:6, 25000, replace = TRUE)
  Antal <- sum(Terninger25000==5)
  Andel <- Antal/25000
  c(Antal,Andel)
}

Femere()


#Opgave 3.2

#Definer en funktion som kaster med seks terninger.

SeksTerninger <- function () {
  die <- 1:6
  dice <- sample(die, size = 6, replace = TRUE)
  sum(dice)
}

#Definer en funktion som kaster de 6 terninger 10000 gange, og giver et output i barplot

sekstusind <- replicate(10000, SeksTerninger())

barplot(table(sekstusind),
        main = "Sum af seks terninger - 10.000 kast",
        xlab = "Sum",
        ylab = "Antal")

#Opgave 3.3

#Kopi af 3.2, dog med 1 mio, replikationer

enmillion <- replicate(1000000, SeksTerninger())

barplot(table(enmillion),
        main = "Sum af seks terninger - 1.000.000 kast",
        xlab = "Sum",
        ylab = "Antal")

#Opgave 3.4 
Matrix1 <- function() {
  FastRække <- 2:6
  TilfældigRække <- sample(c(1, 2, 3, 5, 6))
  cbind(FastRække, TilfældigRække)
}

Matrix1()

#Overstående er opdelt, understående er en funktion så man får et nyt hver gang.


#Opgave 4

#Opgave 4.1

Data <- data.frame(
  Klasse = rep(c("A","B","C","D"), each = 9),
  Uge = rep(seq(1, 9), times = 4),
  Score = rep(seq(9, 81, by = 9), times = 4)
)
View(Data)

#Opgave 4.2

DataNy1 <- data.frame()

for (i in 1:nrow(Data)) {
  if (i %% 3 == 0) {
    DataNy1 <- rbind(DataNy1, data.frame(
      Klasse = Data$Klasse[i], 
      Uge = Data$Uge[i], 
      Score = mean(Data$Score[(i-2):i])
    ))
  }
}

View(DataNy1)

#Opgave 4.3

library("tidyr")

DataNy4 <- pivot_wider(
  DataNy1,
  names_from = Klasse,
  values_from = Score
)
DataNy4

