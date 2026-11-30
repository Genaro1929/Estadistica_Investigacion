trees <- read.csv("DBH_1.csv", header=TRUE)
head(trees)
dbh <- c(16.5, 25.3, 22.1, 17.2, 16.1, 8.1, 34.3, 5.4, 5.7, 11.2, 24.1, 14.5, 7.7, 15.6, 15.9, 10, 17.5, 20.5, 7.8, 27.3, 9.7, 6.5, 23.4, 8.2, 28.5, 10.4, 11.5, 14.3, 17.2, 16.8)

url <- "https://www.agricultura.gob.mx/sites/default/files/sagarpa/document/2025/07/11/2245/14072025-actividades-inspeccion-movilizacion.csv"              
inspeccion <- read.csv(url)
head(inspeccion)

prof_url_2 <- paste0("https://www.agricultura.gob.mx/sites/default/files/sagarpa/document/2025/07/11/2245/14072025-actividades-inspeccion-movilizacion.csv")
senasica <-read.csv(prof_url_2)
head(senasica)

library(repmis) 
conjunto<-source_data("https://www.dropbox.com/s/hmsf07bbayxv6m3/cuadro1.csv?dl=1")
head(conjunto)

library(readr)
file<-paste0("https://raw.githubusercontent.com/mgtagle/202_Analisis_Estadistico_2020/master/cuadro1.csv")
inventario <- read_csv(file)
head(inventario)

# Parte 2
mean(trees$dbh)
# 15.64333
sd(trees$dbh)
# 7.448892

#¿Cuántos individuostieneundiámetromenor(<)a10cm?
sum(trees$dbh < 10)
# 8
#cualessonlos individuosquesoninferioresaldiámetro(dbh<10cm).
which(trees$dbh < 10)
# 6  8  9 13 19 21 22 24

trees.13 <- trees[!(trees$parcela=="2"),]
trees.13

trees.1 <-subset(trees,dbh <=10)
head(trees.1)

mean(trees$dbh)
mean(trees.1$dbh)
hist(trees$dbh,
     xlab = "DBH",
     ylab = "Frecueencia",
     main = "Muestra original trees")
hist(trees.1$dbh,
     xlab = "DBH",
     ylab = "Frecueencia",
     main = "DBH < 10 cm. trees.1")

mamiferos<-read.csv("https://www.openintro.org/data/csv/mammals.csv")
hist(mamiferos$total_sleep)
hist(mamiferos$total_sleep,
     xlim = c(0,20), ylim = c(0,14),
     main = "Total de horas sueño de las 39 especies",
     xlab = "Horas sueño",
     ylab = "Frecuencia",
     las = 1,
     col = "navajowhite")


data("chickwts")
head(chickwts[c(1:2,42:43, 62:64), ])
feeds <- table(chickwts$feed)
feeds
barplot(feeds)
barplot(feeds[order(feeds, decreasing = TRUE)])

barplot(feeds[order(feeds)], 
        col = "#ffc34d", main = "Frecuencias por tipo de alimentación",
        xlab = "Número de Pollos", las=1, horiz= TRUE)

