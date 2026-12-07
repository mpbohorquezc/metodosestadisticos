library(readxl)

tad=read_excel("TAD.xlsx")
head(tad)
summary(tad)
tad$ES=as.factor(tad$ES)
colnames(tad)=c("Edad","Colesterol","IMC","TAD","GEN","ESTRATO")


hist(tad$Colesterol,freq=F,ylab="Densidad",col="orange",ylim=c(0,0.018),main="Distribución de frecuencias de X",xlab="X")
lines(density(tad$Colesterol),col="orange4",lwd=4)
curve(dnorm(x, mean = mean(tad$Colesterol), sd = sd(tad$Colesterol)),60,130,col="midnightblue",add=T,lwd=3)

apply(tad[,1:4],2,mean)
boxplot(tad$Colesterol~tad$GEN,xlab="Género",ylab="Colesterol",col="lightblue")
boxplot(tad$Colesterol~tad$ESTRATO,xlab="Estrato",ylab="Colesterol",col="navy")

library(ggplot2)

# Datos de ejemplo: longitud de sépalos por especie en iris
ggplot(tad, aes(x = Colesterol, y = GEN, color = GEN)) +
  # Dibuja el punto de la media
  stat_summary(fun = mean, geom = "point", size = 3) +
  # Dibuja las barras de error (Intervalo de Confianza del 95%)
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.2) +
  # Opcional: conecta las medias con una línea
  stat_summary(fun = mean, geom = "line", aes(group = 1), color = "gray50", linetype = "dashed") +
  labs(title = "Gráfico de medias con IC 95%",
       x = "Colesterol",
       y = "Género") +
  theme_minimal()

ggplot(tad, aes(x = Colesterol, y = ESTRATO, color = ESTRATO)) +
  # Dibuja el punto de la media
  stat_summary(fun = mean, geom = "point", size = 3) +
  # Dibuja las barras de error (Intervalo de Confianza del 95%)
  stat_summary(fun.data = mean_cl_normal, geom = "errorbar", width = 0.2) +
  # Opcional: conecta las medias con una línea
  stat_summary(fun = mean, geom = "line", aes(group = 1), color = "gray50", linetype = "dashed") +
  labs(title = "Gráfico de medias con IC 95%",
       x = "Colesterol",
       y = "Estrato") +
  theme_minimal()

t.test(Colesterol~GEN,data=tad)
t.test(Colesterol~GEN,data=tad,mu=2)

library(EnvStats)
# Prueba bilateral por defecto
varTest(tad$Colesterol, alternative = "two.sided", sigma.squared = 1270,data=tad)
var.test(tad$Colesterol~tad$GEN, alternative = "two.sided",data=tad)


