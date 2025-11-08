#1. CONFIGURACIÓN INICIAL Y CARGA DE DATOS 
#Limpiamos el entorno de trabajo
rm(list=ls()) 

#Carga la librería 'ggplot2'
library(ggplot2)

#NOTA: La función file.choose() abre una ventana para seleccionar el archivo.
datos <- read.csv(file.choose(), header = TRUE, sep = ";", stringsAsFactors = FALSE, check.names = FALSE)

cat("\n--- Nombres de las Columnas Cargadas ---\n")
print(colnames(datos))
cat("----------------------------------------\n")

#2.PREPARACIÓN DE DATOS (Conversión a Factor para 'SATISFACCION')
codigos_originales <- c(1, 2, 3, 4)
etiquetas_deseadas <- c("Muy Satisfecho", "Satisfecho", "Insatisfecho", "Muy Insatisfecho")
datos$SATISFACCION <- factor(
  datos$SATISFACCION,
  levels = codigos_originales,
  labels = etiquetas_deseadas
)

#EJEMPLO DE CÁLCULO ESTADÍSTICO PARA VERIFICAR LA CARGA
cat("--- Verificación de datos cargados ---\n")
print(paste("Media del peso (KG.):", round(mean(datos$`PESO KG.`), 2)))
print(table(datos$GENERO))
cat("--------------------------------------\n")

#3.CÁLCULO DE PROPORCIONES 
tabla_frecuencia <- table(datos$SATISFACCION)
proporciones <- prop.table(tabla_frecuencia)
print("--- Proporciones de Satisfacción (Probabilidad 'p') ---")
print(proporciones) 
cat("------------------------------------------------------\n")

#4.CÁLCULO DE DISTRIBUCIONES (Ejercicios 5, 6 y 7)
# --- PARÁMETROS FIJOS ---
p_muy_satisfecho <- 0.5238 
p_satisfecho <- 0.3238
p_insatisfecho <- 0.1048
p_muy_insatisfecho <- 0.0476
n_binomial <- 16 
lambda_min <- 0.5 
media_normal <- 167.31 
desviacion_normal <- 7.61 

##Consigna 5: Distribución Binomial (n = 16)

print("--- Consigna 5: Distribución Binomial (Cálculos) ---")
resultado_5a <- 1 - pbinom(9, size=n_binomial, prob=p_muy_satisfecho)
cat("5.a. P(X > 9) (Muy satisfechos):", round(resultado_5a, 4), "\n") 
resultado_5b <- pbinom(8, size=n_binomial, prob=p_satisfecho) - pbinom(3, size=n_binomial, prob=p_satisfecho)
cat("5.b. P(4 <= X <= 8) (Satisfechos):", round(resultado_5b, 4), "\n")
resultado_5c <- pbinom(4, size=n_binomial, prob=p_insatisfecho)
cat("5.c. P(X < 5) (Insatisfechos):", round(resultado_5c, 4), "\n")
resultado_5d <- dbinom(10, size=n_binomial, prob=p_muy_insatisfecho)
cat("5.d. P(X = 10) (Muy insatisfechos):", resultado_5d, "\n")
cat("---------------------------------------------------\n")

#GRÁFICO BINOMIAL (Ejemplo: Muy Satisfechos)
k_valores_bin <- 0:n_binomial
probabilidades_bin <- dbinom(k_valores_bin, size = n_binomial, prob = p_muy_satisfecho)
df_binomial <- data.frame(Exitos = k_valores_bin, Probabilidad = probabilidades_bin)

print("--- Gráfico de Distribución Binomial (Muy Satisfechos) ---")
ggplot(df_binomial, aes(x = Exitos, y = Probabilidad)) +
  geom_bar(stat = "identity", fill = "#0072B2", color = "black") + 
  labs(
    title = paste("Distribución Binomial de 'Muy Satisfechos' (n=", n_binomial, ", p=", round(p_muy_satisfecho, 4), ")"),
    x = "Número de Éxitos (k)",
    y = "P(X = k)"
  ) +
  geom_vline(xintercept = 9.5, linetype = "dashed", color = "red") + 
  theme_minimal()
# ----------------------------------------------------


##Consigna 6: Distribución de Poisson

print("--- Consigna 6: Distribución de Poisson (Cálculos) ---")
lambda_20min <- lambda_min * 20
resultado_6a <- 1 - ppois(5, lambda=lambda_20min)
cat("6.a. P(X >= 6) en 20 min (λ=10):", round(resultado_6a, 4), "\n")
lambda_40min <- lambda_min * 40
resultado_6b <- ppois(12, lambda=lambda_40min)
cat("6.b. P(X <= 12) en 40 min (λ=20):", round(resultado_6b, 4), "\n")
lambda_30min <- 15
resultado_6c <- ppois(9, lambda=lambda_30min) - ppois(7, lambda=lambda_30min)
cat("6.c. P(7 < X < 10) en 30 min (λ=15):", round(resultado_6c, 4), "\n")
cat("--------------------------------------------------------\n")

#GRÁFICO POISSON 
k_valores_poi <- 0:30 
probabilidades_poi <- dpois(k_valores_poi, lambda = lambda_30min)
df_poisson <- data.frame(Eventos = k_valores_poi, Probabilidad = probabilidades_poi)

print("--- Gráfico de Distribución de Poisson (λ=15) ---")
ggplot(df_poisson, aes(x = Eventos, y = Probabilidad)) +
  geom_bar(stat = "identity", fill = "#D55E00", color = "black") + 
  labs(
    title = paste("Distribución de Poisson (λ=", lambda_30min, " en 30 min)"),
    x = "Número de Consultas (k)",
    y = "P(X = k)"
  ) +
  geom_vline(xintercept = 7.5, linetype = "dotted", color = "darkgreen") + 
  geom_vline(xintercept = 10.5, linetype = "dotted", color = "darkgreen") +
  theme_minimal()

##Consigna 7: Distribución Normal

print("--- Consigna 7: Distribución Normal (Cálculos) ---")
resultado_7a <- 1 - pnorm(179, mean=media_normal, sd=desviacion_normal)
cat("7.a. P(X >= 179 cm):", round(resultado_7a, 4), "\n")
resultado_7b <- pnorm(172, mean=media_normal, sd=desviacion_normal) - pnorm(147, mean=media_normal, sd=desviacion_normal)
cat("7.b. P(147 <= X <= 172 cm):", round(resultado_7b, 4), "\n")
resultado_7c <- qnorm(0.975, mean=media_normal, sd=desviacion_normal)
cat("7.c. Valor (cm) que excede al 97.5%:", round(resultado_7c, 2), "\n")
cat("----------------------------------------------------------\n")

#GRÁFICO NORMAL (Con Sombreado de Cuantil 0.975)
x_valores_norm <- seq(media_normal - 4 * desviacion_normal, media_normal + 4 * desviacion_normal, length.out = 500)
densidad_norm <- dnorm(x_valores_norm, mean = media_normal, sd = desviacion_normal)
df_normal <- data.frame(Altura = x_valores_norm, Densidad = densidad_norm)
valor_cuantil <- resultado_7c
x_sombreado <- x_valores_norm[x_valores_norm >= valor_cuantil]
densidad_sombreada <- densidad_norm[x_valores_norm >= valor_cuantil]

print("--- Gráfico de Distribución Normal ---")
ggplot(df_normal, aes(x = Altura, y = Densidad)) +
  geom_line(color = "#009E73", linewidth = 1) + 
  geom_area(data = data.frame(Altura = x_sombreado, Densidad = densidad_sombreada), 
            aes(x = Altura, y = Densidad), fill = "#CC79A7", alpha = 0.6) + 
  geom_vline(xintercept = valor_cuantil, linetype = "dashed", color = "red") +
  labs(
    title = paste("Distribución Normal de Alturas (µ=", round(media_normal, 2), ", σ=", round(desviacion_normal, 2), ")"),
    x = "Altura (cm)",
    y = "Densidad de Probabilidad"
  ) +
  theme_minimal()

#FIN DEL CÓDIGO
