#Exercício 1
dados <- read.table("Carga_no_ponto_de_falha.txt", header = TRUE)
dados

names(dados)
carga <- dados$Carga

mean(carga)
sd(carga)
length(carga)

t.test(carga, mu = 10, alternative = "greater", conf.level = 0.95)

#Exercicio 2
dados <- read_excel("catalisadores.xlsx")

cat1 <- as.numeric(dados$catalisador_1)
cat2 <- as.numeric(dados$catalisador_2)

mean(cat1, na.rm = TRUE); sd(cat1, na.rm = TRUE); length(cat1)
mean(cat2, na.rm = TRUE); sd(cat2, na.rm = TRUE); length(cat2)

t.test(cat1[!is.na(cat1)], cat2[!is.na(cat2)],
       alternative = "two.sided", var.equal = TRUE, conf.level = 0.95)

#Exercicio 3

a<-rnorm(11, sd = 5.1)
a

b<-rnorm(16, sd = 4.7)
b

var.test(a, b, ratio = 1, alternative = "t", conf.level = 0.90)

#Exercicio 4

dados2 <- read.table("Carga_no_ponto_de_falha.txt", header = TRUE)

head(dados2)

coluna <- dados2$Carga  

cat("Média:", mean(coluna), "\n")
cat("Desvio padrão:", sd(coluna), "\n")
cat("Número de observações:", length(coluna), "\n")

shapiro_res <- shapiro.test(coluna)
cat("Shapiro-Wilk p-value:", shapiro_res$p.value, "\n")

hist(coluna, breaks = 10, probability = TRUE,
     main = "Histograma da carga no ponto de falha",
     xlab = "Carga (MPa)")
lines(density(coluna), col = "blue", lwd = 2)

qqnorm(coluna, main = "Q-Q Plot - Normalidade dos dados")
qqline(coluna, col = "red", lwd = 2)


#Exercicio 5

dados3 <- read_excel("catalisadores.xlsx")
head(dados3)

cat1 <- as.numeric(dados$catalisador_1)
cat2 <- as.numeric(dados$catalisador_2)

shapiro.test(cat1)
shapiro.test(cat2)

par(mfrow = c(2,2))

hist(cat1, probability = TRUE, main = "Catalisador 1 - Histograma",
     xlab = "Rendimento", col = "lightblue")
lines(density(cat1), col = "blue", lwd = 2)
qqnorm(cat1, main = "Q-Q Plot - Catalisador 1")
qqline(cat1, col = "red", lwd = 2)

hist(cat2, probability = TRUE, main = "Catalisador 2 - Histograma",
     xlab = "Rendimento", col = "lightgreen")
lines(density(cat2), col = "darkgreen", lwd = 2)
qqnorm(cat2, main = "Q-Q Plot - Catalisador 2")
qqline(cat2, col = "red", lwd = 2)