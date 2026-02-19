
set.seed(1974)
# Tu semilla personal - NO CAMBIAR
# Tamaños muestrales
n_control <- 54
n_test <- 40
# Simulación de datos
# Grupo Control: Recomendador_Colaborativo
datos_control <- rnorm(n_control, mean = 65, sd = 18)
# Grupo Test: Recomendador_Embeddings
# (puede haber o no un efecto real - tú debes descubrirlo)
datos_test <- rnorm(n_test, mean = 69, sd = 20)
# Crear dataframe
df_examen <- data.frame(
  Grupo = factor(c(rep("Recomendador_Colaborativo", n_control),
                   rep("Recomendador_Embeddings", n_test))),
  Valor = c(datos_control, datos_test)
)
# Verificar estructura
str(df_examen)
summary(df_examen)
library(dplyr)

# 1)
estadisticos <- df_examen %>%
  group_by(Grupo) %>%
  summarise(
    n=n(),
    media = mean(Valor),
    DS_tipica = sd(Valor),
  )
print(estadisticos)
boxplot(Valor ~ Grupo, data=df_examen,
        main= 'comparacion de valor del carrito',
        col=c('blue','orange'),
        ylab="valor en euro",
        xlab='tipos'
        )

# 2a) Método de Momentos
mu_MM <- mean(datos_test)
sigma2_MM <- var(datos_test)
cat("μ̂_MM =", round(mu_MM, 4), "€\n")
cat("σ²_MM =", round(sigma2_MM, 4), "€²\n")

# 2b) MLE 
mu_MLE <- mean(datos_test)
sigma2_MLE <- sum((datos_test - mu_MLE)^2) / n_test  
cat("\nMáxima Verosimilitud (MLE):\n")
cat("μ̂_MLE =", round(mu_MLE, 4), "€\n")
cat("σ²_MLE =", round(sigma2_MLE, 4), "€²\n")

# 3a)
# Interval de confiansa de control
test_IC_control <- t.test(datos_control, conf.level = 0.975)

# Interval de confiansa de test
test_IC_test <- t.test(datos_test, conf.level = 0.975)

# 2. Mostrar Tabla 
if(require(knitr)){
  kable(df_resultados_ic, digits = 2, caption = "Tabla 1: Intervalos de Confianza (97.5%) para la Media del Carrito")
} else {
  print(df_resultados_ic)
}
# 3. Gráfico de Intervalos
library(ggplot2)
ggplot(df_resultados_ic, aes(x = Grupo, y = Media, color = Grupo)) +
  geom_point(size = 4) + # Punto para la media
  geom_errorbar(aes(ymin = IC_Inferior, ymax = IC_Superior), width = 0.2, size = 1) + # Barras de error
  labs(
    title = "Comparación de Intervalos de Confianza (97.5%)",
    subtitle = "Media muestral con barras de error",
    y = "Valor Medio del Carrito (€)",
    x = "Sistema de Recomendación"
  ) +
  theme_minimal() +
  theme(legend.position = "none") 

# 4b)
t_test_result <- t.test(datos_test, datos_control, 
                        alternative = "two.sided", 
                        var.equal = FALSE) # Asumimos varianzas no iguales por seguridad
print(t_test_result)
print("p_valor = 0.2897")
print("estadistico t = -1.07")
print("IC de la diferencia [-12.54;3.79]")
print("grados de libertad : 76.76")

#5a)
# 1. Calcular la Desviación Típica Agrupada (Pooled SD)
sd_control <- sd(datos_control)
sd_test <- sd(datos_test)
sd_promedio <- sqrt((sd_control^2 + sd_test^2) / 2) # Aproximación estándar

print(paste("Desviación típica promedio estimada:", round(sd_promedio, 2)))

# 2. Calcular la Potencia ACTUAL del estudio
# Usamos n=40 (el grupo más pequeño) para ser conservadores
potencia_actual <- power.t.test(n = 40, 
                                delta = 3,         # La diferencia que queremos detectar (3€)
                                sd = sd_promedio,  
                                sig.level = 0.05,  # Nivel de significación
                                type = "two.sample",
                                alternative = "two.sided")

print("--- Potencia Actual del Estudio ---")
print(potencia_actual)


