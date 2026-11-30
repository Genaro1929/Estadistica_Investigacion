##Genaro Lopez Grimaldo
datos <- data.frame(
  Parcela = sprintf("P%02d", 1:30),
  Tratamiento = factor(
    rep(c("Testigo", "Ligero", "Moderado"), each = 10),
    levels = c("Testigo", "Ligero", "Moderado")
  ),
  Area_basal_inicial = c(
    24, 29, 22, 33, 27, 31, 25, 35, 28, 30,
    25, 30, 23, 32, 28, 34, 26, 35, 29, 31,
    23, 28, 24, 34, 27, 32, 26, 35, 29, 31
  ),
  Incremento = c(
    1.05, 1.28, 1.11, 1.38, 1.13, 1.42, 1.24, 1.39, 1.17, 1.33,
    1.32, 1.61, 1.38, 1.57, 1.47, 1.76, 1.49, 1.68, 1.53, 1.59,
    1.59, 1.82, 1.62, 1.96, 1.72, 1.91, 1.74, 2.03, 1.79, 1.92
  )
)
##Estadística_descriptiva_y_representación_gráfica
mean(datos$Area_basal_inicial)
Testigo <- datos[(datos$Tratamiento=="Testigo"),]
Ligero <- datos[(datos$Tratamiento=="Ligero"),]
Moderado <- datos[(datos$Tratamiento=="Moderado"),]
tapply(datos$Incremento, datos$Tratamiento, mean
)
library(dplyr)

tabla <- datos %>%
  group_by(Tratamiento) %>%
  summarise(
    n = sum(!is.na(Incremento)),
    Media = mean(Incremento, na.rm = TRUE),
    Mediana = median(Incremento, na.rm = TRUE),
    DE = sd(Incremento, na.rm = TRUE),
    Varianza = var(Incremento, na.rm = TRUE),
    Minimo = min(Incremento, na.rm = TRUE),
    Maximo = max(Incremento, na.rm = TRUE),
    CV_pct = (DE / Media) * 100,
    .groups = "drop"
  )

print(tabla)
##Comparación_visual_de_tratamientos

# Guardar la configuración gráfica
op <- par(no.readonly = TRUE)

# Márgenes: inferior, izquierdo, superior y derecho
par(mar = c(5, 7, 3, 2))

boxplot(
  Incremento ~ Tratamiento,
  data = datos,
  col = c("#D9D9D9", "#A6CEE3", "#B2DF8A"),
  xlab = "Tratamiento",
  ylab = expression(
    "Incremento de área basal (" *
      plain(m)^2 ~ plain(ha)^{-1} ~ "año"^{-1} * ")"
  ),
  outline = FALSE
)

set.seed(123)

stripchart(
  Incremento ~ Tratamiento,
  data = datos,
  vertical = TRUE,
  method = "jitter",
  jitter = 0.10,
  pch = 16,
  col = "#333333",
  add = TRUE
)
modelo_reg <- lm(Incremento ~ Area_basal_inicial, data = testigo)

plot(
  testigo$Area_basal_inicial, testigo$Incremento,
  pch = 16, col = "green",
  xlab = "Área basal inicial (m² ha⁻¹)",
  ylab = "Incremento de área basal (m² ha⁻¹ año⁻¹)"
)
abline(modelo_reg, col = "red", lwd = 2)
# Restaurar la configuración
par(op)

##Correlación_de_Pearson
testigo <- subset(datos, Tratamiento == "Testigo")
dos_grupos <- droplevels(
  subset(datos, Tratamiento %in% c("Testigo", "Moderado"))
)
resultado_cor <- cor.test(
  testigo$Area_basal_inicial, testigo$Incremento,
  method = "pearson", alternative = "two.sided"
)
resultado_cor

##Regresión_lineal_simple
modelo_reg <- lm(Incremento ~ Area_basal_inicial, data = testigo)
summary(modelo_reg)
confint(modelo_reg)
plot(
  testigo$Area_basal_inicial, testigo$Incremento,
  pch = 16, col = "#2166AC",
  xlab = "Área basal inicial (m² ha⁻¹)",
  ylab = "Incremento de área basal (m² ha⁻¹ año⁻¹)"
)
abline(modelo_reg, col = "#B2182B", lwd = 2)

##Estimación_dentro_del_intervalo_observado
predict(
  modelo_reg,
  newdata = data.frame(Area_basal_inicial = 30),
  interval = "confidence", level = 0.95
)
resultado_t <- t.test(
  Incremento ~ Tratamiento, data = dos_grupos,
  alternative = "two.sided", var.equal = TRUE,
  conf.level = 0.95
)
resultado_t
modelo_anova <- aov(Incremento ~ Tratamiento, data = datos)
summary(modelo_anova)
par(mfrow = c(1, 2))
plot(modelo_reg, which = 1)
plot(modelo_reg, which = 2)
par(mfrow = c(1, 1))
par(mfrow = c(1, 2))
plot(modelo_anova, which = 1)
plot(modelo_anova, which = 2)
par(mfrow = c(1, 1))
