library(readxl)

tad=read_excel("TAD.xlsx")
head(tad)
summary(tad)
tad$ES=as.factor(tad$ES)
colnames(tad)=c("Edad","Colesterol","IMC","TAD","GÉNERO","ESTRATO")

apply(tad[,1:4],2,mean)
boxplot(tad$Colesterol~tad$GÉNERO )
boxplot(tad$Colesterol~tad$ESTRATO)

library(ggplot2)

# Datos de ejemplo: longitud de sépalos por especie en iris
ggplot(tad, aes(x = Colesterol, y = GÉNERO, color = GÉNERO)) +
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

t.test(Colesterol~Género,data=tad)
t.test(tad$Colesterol-tad$Género,data=tad,mu=2)
t.test(tad$Colesterol-tad$ES,data=tad)

library(EnvStats)
# Prueba bilateral por defecto
varTest(tad$Colesterol, alternative = "two.sided", sigma.squared = 0.05)
var.test(tad$Colesterol~tad$GÉNERO, alternative = "two.sided")


