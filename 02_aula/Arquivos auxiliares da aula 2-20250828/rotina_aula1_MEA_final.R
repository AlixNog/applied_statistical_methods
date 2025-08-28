###### rotina aula 1

# para chamar arquivo externo siga os passos a seguir
#1?) mudar diretorio: Session
#2?) set working directory
#3?) choose directory
#4?) escolher pasta com arquivo "nome.txt"

## variavel refri
dados=read.table("marca.txt", header=T)
dados
var=dados$refri
## calcular o n
n=length(var); n

## tabular os valores da variavel
tvar=table(var); tvar # freq. absoluta
names(tvar)
# freq. relativa
fr=tvar/n; fr 
sum(fr)
# freq percentual
fp=fr*100; fp

tab=data.frame(tvar); tab #Freq. absoluta
tab$fr=fr
tab$fp=fp
View(tab)
library(openxlsx)
write.xlsx(tab, "tab_ex1a.xlsx")

# # criando gr?fico de pizza
pie(tvar) #versao padrao do R
pie(tvar, col=c("darkred", "blue", "green", "pink",
                "gray"), 
    labels=c("Coca-Cola clássica","Coca-Cola zero","Pepsi",
             "Schweppes","Sprite"), 
    main="Dados de venda")

## para colocar as contagens no grafico
varv = paste(c("Coca-Cola clássica","Coca-Cola zero",
                "Pepsi",
                "Schweppes","Sprite"), "\n", 
              fp,"%", sep=" ")
pie(tvar, col=c(2,3,7,8,10), labels=varv, 
    main="Dados de venda")

barplot(tvar)
barplot(tvar, col=c("darkred", "blue", "green", "pink",
                             "red"), 
        ylab="Frequências absolutas", 
        names=c("Coca-Cola clássica","Coca-Cola zero",
                "Pepsi","Schweppes","Sprite"), 
        las=2, cex.names = 0.5, ylim=c(0,20))

###############################
###########    exemplo 2    ###
###############################
dados1=read.table("mensagens.txt", header = TRUE)
dados1
head(dados1)
summary(dados1)

## calcular o n
x1<-dados1$x
x1

n1=length(x1)
n1

## frequencias
tab1=table(x1); tab1 # freq. absoluta
fr=tab1/n1; fr 
round(fr, 4)
sum(round(fr, 4))
fp=fr*100; fp
round(fp,2)

## frequencias acumuladas
Fa=c(0, cumsum(tab1)); Fa # freq. acumulada absoluta
Fr=Fa/n1; Fr             # freq. acumulada relativa
Fp=Fr*100; Fp           # freq. acumulada pecentual

## medidas descritivas
median(x1) # mediana

mean(x1) # media

A=max(x1)-min(x1); A # amplitude

# variancia
var(x1)

# desvio padrao
sd(x1)

#graficos
pie(tab1, col=rainbow(6), main="Mensagens")
barplot(tab1, col="grey", ylab="Frequ?ncias absolutas", 
        horiz=FALSE, xlab="N?mero de Mensagens",
        ylim=c(0,25))

#grafico de linhas
plot(tab1, type = "h", ylab="Frequ?ncias absolutas", 
     xlab="N?mero de Mensagens", col="red")

plot(fp, type = "h", ylab="Frequ?ncias percentual", 
     xlab="N?mero de Mensagens", col="red", ylim=c(0,25))

###############################
###########    exemplo 3    ###
###############################
dados=read.table("chuva.txt", header = TRUE)
dados

summary(dados)

## Histograma
x<-dados$x
n=length(x)
hist(x) # forma basica

# melhorando a aparencia
h1=hist(x, breaks="Sturges", axes=FALSE,
        main="Histograma da precipitação",
        xlab="Precipitação (mm)", 
        ylab="Frequências absolutas",
        col="lightblue")
axis(1,at=round(h1$breaks,1))
axis(2,at=seq(0,30,by=2), las=2)

# Boxplot
boxplot(x)
boxplot(x,horizontal = FALSE, col="lightgreen")

# Distribuicao de frequencias
# ponto medio da classes
h1$mids
## frequ?ncias simples
fa=h1$counts; fa # frequencia absoluta
fr=fa/n; fr      # frequencia relativa
fp=fr*100; fp    # frequencia percentual
## frequencias acumuladas
Fa=c(0, cumsum(fa)); Fa # freq. acumulada absoluta
Fr=Fa/n; Fr             # freq. acumulada relativa
Fp=Fr*100; Fp           # freq. acumulada pecentual

#### medidas descritivas
####### medidas descritivas
mean(x)            # m?dia
median(x)          # mediana
sd(x)              # desvio-padr?o
quantile(x)        # quantis
 
# vari?ncia
var(x)
sd(x)      # desvio-padr?o

A=max(x)-min(x); A # amplitude

CV=sd(x)/mean(x)*100;CV #coeficiente de varia??o

# v?rias medidas de uma vez
library(fBasics)
basicStats(x)

##### Inferencia

## teste de hipoteses
shapiro.test(x)

library(MASS)
?fitdistr
fit=fitdistr(x, densfun="normal")
fit

par1=fit$estimate[1]; par1
par2=fit$estimate[2]; par2

## teste de Kolmogorov-Smirnov
ks.test(x, "pnorm", par1, par2, 
        alternative = "two.sided")
?ks.test
## Intervalo de confianca
#necess?rio instalar o pacote asbio
library(asbio)
?ci.mu.t
res=ci.mu.t(x,conf=0.95,summarized=FALSE)
res
res$margin   #margem de erro

###### Probabilidades
# exemplo 5 (a) (P[X>1800])
pnorm(1800, mean=par1, sd=par2, lower.tail=FALSE)
# exemplo 5 (b) (P[X<1000])
pnorm(1000, mean=par1, sd=par2)
# exemplo 5 (c)
qnorm(0.01, mean=par1, sd=par2, 
      lower.tail=FALSE)

#amostragem
?sample
xn1=sample(x, size=10)
xn1
m1=mean(xn1)
xn2=sample(x, size=30, replace=FALSE)
xn2
m2=mean(xn2)
xn3=sample(x, size=50, replace=FALSE)
xn3
m3=mean(xn3)
xn4=sample(x, size=100, replace=FALSE)
xn4
m4=mean(xn4)

medias <- c(m1,m2,m3,m4)
# gr?ficos de dispers?o
plot(medias, pch=16)
abline(h=par1, col=2, lwd=2)

