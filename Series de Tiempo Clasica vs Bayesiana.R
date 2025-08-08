# Cargar librerías necesarias
library(forecast)
library(tseries)
library(ggplot2)
library(quantmod)    #Para descargar los datos 
library(zoo)         #interpolación


##########33# Descargar los datos
# Parámetros para la descarga de datos
Compania <- "USDCLP=X"  # Para USD/CLP
Fecha_inicio <- as.Date("2003-12-01")  # Fecha de inicio
Fecha_Termino <- as.Date("2024-12-31")   # Fecha de término actual del sistema
getSymbols(Compania, src = "yahoo", from = Fecha_inicio, to = Fecha_Termino)
Datos <- as.data.frame(get(Compania))

#Pre-Procesamiento y Limpieza de Datos

Datos$Fecha <- as.Date(rownames(Datos))# Crear columna de fechas
Datos$`USDCLP=X.Volume` <- NULL # Eliminar la columna de volumen

# Renombrar las columnas
colnames(Datos) <- c("Apertura", "Maximo", "Minimo", "Cierre", "Cierre_Ajustado", "Fecha")


Datos[Datos < 100] <- NA # Convertir valores menores a un umbral en NA

# Reemplazar NA con interpolación lineal
##Nota: la base de datos venia con valores NA ademas de los
#       que se agregan con el humbral para la interpolacion
library(dplyr)
Datos <- Datos %>%
  mutate(across(c(Apertura, Maximo, Minimo, Cierre, Cierre_Ajustado), 
                ~ na.approx(., na.rm = FALSE)))

# Paso 1: Inspección Inicial
summary(Datos)  # Resumen estadístico
head(Datos)
str(Datos)


# Crear la serie temporal con fechas explícitas
time_series <- zoo(Datos$Cierre_Ajustado, order.by = Datos$Fecha)

# Graficar la serie temporal para verificar las fechas
autoplot(time_series) +
  ggtitle("Serie Temporal Para USD/CLP") +
  ylab("Valor") +
  xlab("Fecha")


# Graficar la serie temporal
autoplot(time_series) +
  ggtitle("Serie Temporal Real") +
  ylab("Valor") +
  xlab("Tiempo")



# Ajustar modelo ARIMA automáticamente
model <- auto.arima(time_series, seasonal = TRUE)

# Mostrar detalles del modelo
cat("Modelo ARIMA seleccionado:\n")
print(model)

# Validar residuos del modelo
checkresiduals(model)

# Función para dividir la serie en folds para validación cruzada
time_series_cv <- function(series, k, test_size) {
  n <- length(series)
  folds <- list()
  
  for (i in 1:k) {
    train_end <- n - (k - i + 1) * test_size
    train <- series[1:train_end]
    test <- series[(train_end + 1):(train_end + test_size)]
    folds[[i]] <- list(train = train, test = test)
  }
  return(folds)
}

# Parámetros para validación cruzada
k <- 5  # Número de folds
test_size <- 365  # Tamaño del conjunto de prueba

# Generar folds
folds <- time_series_cv(time_series, k, test_size)


# Validación cruzada manual
errors <- sapply(folds, function(fold) {
  train <- fold$train
  test <- fold$test
  
  # Ajustar modelo ARIMA al conjunto de entrenamiento
  model_cv <- auto.arima(train, seasonal = TRUE)
  
  # Predecir para el conjunto de prueba
  forecast_cv <- forecast(model_cv, h = length(test))
  
  # Calcular el MSE y el MAPE
  mse <- mean((forecast_cv$mean - test)^2)
  mape <- mean(abs((forecast_cv$mean - test) / test)) * 100
  
  return(c(MSE = mse, MAPE = mape))
})

# Resultados de validación cruzada
errors <- t(errors)
colnames(errors) <- c("MSE", "MAPE")
rownames(errors) <- paste0("Fold_", 1:k)

print(errors)
cat("Promedio de MSE:", mean(errors[, "MSE"]), "\n")
cat("Promedio de MAPE:", mean(errors[, "MAPE"]), "%\n")
# Calcular AIC y BIC del modelo seleccionado
aic_model <- AIC(model)  # Calcular AIC
bic_model <- BIC(model)  # Calcular BIC
cat("Métricas del Modelo ARIMA seleccionado:\n")
cat("AIC:", aic_model, "\n")
cat("BIC:", bic_model, "\n")



# Ajuste final del modelo ARIMA y predicción futura
model <- auto.arima(time_series, seasonal = TRUE)
forecast_model <- forecast(model, h = test_size)

# Crear fechas para las predicciones
forecast_dates <- seq(from = max(index(time_series)), by = "1 day", length.out = test_size)

# Crear data.frame para la serie original y predicciones
combined_df <- data.frame(
  Fecha = c(index(time_series), forecast_dates),
  Valor = c(coredata(time_series), as.numeric(forecast_model$mean)),
  Tipo = c(rep("Observado", length(time_series)), rep("Predicción", length(forecast_dates)))
)

# Crear un data.frame para los límites de confianza
forecast_df <- data.frame(
  Fecha = forecast_dates,
  Lower = forecast_model$lower[, 2],  # Intervalo de confianza al 95%
  Upper = forecast_model$upper[, 2]
)

# Graficar con los intervalos de confianza
ggplot() +
  # Agregar la serie observada
  geom_line(data = combined_df %>% filter(Tipo == "Observado"), aes(x = Fecha, y = Valor, color = Tipo), size = 0.5) +
  # Agregar la predicción
  geom_line(data = combined_df %>% filter(Tipo == "Predicción"), aes(x = Fecha, y = Valor, color = Tipo), size = 0.5) +
  # Agregar el intervalo de confianza
  geom_ribbon(data = forecast_df, aes(x = Fecha, ymin = Lower, ymax = Upper), fill = "blue", alpha = 0.2) +
  # Personalizar el gráfico
  ggtitle("Serie Temporal con Predicción ARIMA e Intervalo de Confianza") +
  ylab("Valor") +
  xlab("Fecha") +
  scale_color_manual(values = c("Observado" = "black", "Predicción" = "blue")) +
  theme_minimal()


# Validación de supuestos
residuos <- as.numeric(residuals(model))

# Histograma y densidad
ggplot(data = data.frame(residuos), aes(x = residuos)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "skyblue", color = "black") +
  geom_density(color = "red") +
  ggtitle("Distribución de Residuos (Normalidad)") +
  xlab("Residuos") +
  ylab("Densidad") +
  theme_minimal()

# Gráfico Q-Q Plot
qqnorm(residuos)
qqline(residuos, col = "red")

# Prueba de Kolmogorov-Smirnov
ks_test <- ks.test(residuos, "pnorm", mean(residuos), sd(residuos))
cat("Prueba de Kolmogorov-Smirnov:\n")
print(ks_test)

# Correlograma (ACF) de los residuos
ggAcf(residuos) +
  ggtitle("Autocorrelación de Residuos (ACF)") +
  theme_minimal()

# Prueba de Ljung-Box
ljung_box <- Box.test(residuos, lag = 10, type = "Ljung-Box")
cat("Prueba de Ljung-Box:\n")
print(ljung_box)

# Verificar homocedasticidad con gráfico y Breusch-Pagan
ggplot(data = data.frame(Tiempo = 1:length(residuos), Residuos = residuos),
       aes(x = Tiempo, y = Residuos)) +
  geom_point(color = "blue") +
  geom_smooth(method = "loess", color = "red", se = FALSE) +
  ggtitle("Residuos vs Tiempo (Homocedasticidad)") +
  xlab("Tiempo") +
  ylab("Residuos") +
  theme_minimal()

# Prueba de Breusch-Pagan
tiempo <- 1:length(residuos)
modelo_bp <- lm(residuos ~ tiempo)
bp_test <- bptest(modelo_bp)
cat("Prueba de Breusch-Pagan:\n")
print(bp_test)
str(forecast_model)

#Parte 2 
cat("\n\n===== Parte número 2 : Inferencia Bayesiana =====\n")

Datos = data.frame("Cierre_Ajustado" = coredata(time_series) ,"Fecha" = index(time_series))
attach(Datos)

data_list <- list(n = length(Cierre_Ajustado), y = Cierre_Ajustado)

parameters <- c("phi1", "tau", "sigma2")

inits <- function() {
  list(
    phi1 = runif(1, -1, 1),  # Valor inicial aleatorio para phi1
    tau = 1                  # Valor inicial para tau
  )
}

Modelo_Var_1 <- "
model {
  for (t in 3:n) {
    # Ecuación del modelo ARIMA(1,1,0)
    y[t] ~ dnorm(mu[t], tau)  # Observación con media mu[t] y precisión tau
    mu[t] <- y[t-1] + phi1 * (y[t-1] - y[t-2])  # Componente autorregresivo diferenciado
  }

  # Priori para phi1
  phi1 ~ dunif(-1, 1)  # Uniforme entre -1 y 1 para garantizar estacionariedad
  
  # Priori para tau (precisión)
  tau ~ dgamma(1, 1)   # Priori vaga para la precisión (media = 1, varianza = 1)
  
  # Varianza como función de tau
  sigma2 <- 1 / tau    # La varianza es el inverso de la precisión
}
"


Modelo_Var_10 <- "
model {
  for (t in 3:n) {
    # Ecuación del modelo ARIMA(1,1,0)
    y[t] ~ dnorm(mu[t], tau)  # Observación con media mu[t] y precisión tau
    mu[t] <- y[t-1] + phi1 * (y[t-1] - y[t-2])  # Componente autorregresivo diferenciado
  }

  # Priori para phi1
  phi1 ~ dunif(-1, 1)  # Uniforme entre -1 y 1 para garantizar estacionariedad
  
  # Priori para tau (precisión)
  tau ~ dgamma(0.1, 0.1)   # Priori vaga para la precisión (media = 1, varianza = 1)
  
  # Varianza como función de tau
  sigma2 <- 1 / tau    # La varianza es el inverso de la precisión
}

"
Modelo_Var_100 <- "
model {
  for (t in 3:n) {
    # Ecuación del modelo ARIMA(1,1,0)
    y[t] ~ dnorm(mu[t], tau)  # Observación con media mu[t] y precisión tau
    mu[t] <- y[t-1] + phi1 * (y[t-1] - y[t-2])  # Componente autorregresivo diferenciado
  }

  # Priori para phi1
  phi1 ~ dunif(-1, 1)  # Uniforme entre -1 y 1 para garantizar estacionariedad
  
  # Priori para tau (precisión)
  tau ~ dgamma(0.01, 0.01)   # Priori vaga para la precisión (media = 1, varianza = 1)
  
  # Varianza como función de tau
  sigma2 <- 1 / tau    # La varianza es el inverso de la precisión
}

"

writeLines(Modelo_Var_1, "C:\\Users\\probook\\Desktop\\Proyecto_Bayesiana\\Modelo_Var_1.txt")
writeLines(Modelo_Var_10, "C:\\Users\\probook\\Desktop\\Proyecto_Bayesiana\\Modelo_Var_10.txt")
writeLines(Modelo_Var_100, "C:\\Users\\probook\\Desktop\\Proyecto_Bayesiana\\Modelo_Var_100.txt")


library(R2OpenBUGS)


model_output_Var_1 <- bugs(
  data = data_list,
  inits = inits,
  parameters  = parameters,
  model.file = "C:\\Users\\probook\\Desktop\\Proyecto_Bayesiana\\Modelo_Var_1.txt",
  n.chains = 3,
  n.thin = 5,
  n.iter = 2000,
  n.burnin = 500,
  OpenBUGS.pgm = "C:\\Program Files (x86)\\OpenBUGS\\OpenBUGS323\\OpenBUGS.exe",
  debug = FALSE
)

model_output_Var_10 <- bugs(
  data = data_list,
  inits = inits,
  parameters  = parameters,
  model.file = "C:\\Users\\probook\\Desktop\\Proyecto_Bayesiana\\Modelo_Var_10.txt",
  n.chains = 3,
  n.thin = 5,
  n.iter = 2000,
  n.burnin = 500,
  OpenBUGS.pgm = "C:\\Program Files (x86)\\OpenBUGS\\OpenBUGS323\\OpenBUGS.exe",
  debug = FALSE
)

model_output_Var_100 <- bugs(
  data = data_list,
  inits = inits,
  parameters  = parameters,
  model.file = "C:\\Users\\probook\\Desktop\\Proyecto_Bayesiana\\Modelo_Var_100.txt",
  n.chains = 3,
  n.thin = 5,
  n.iter = 2000,
  n.burnin = 500,
  OpenBUGS.pgm = "C:\\Program Files (x86)\\OpenBUGS\\OpenBUGS323\\OpenBUGS.exe",
  debug = FALSE
)

# ts Series para cada modelo
# Varianza 1
ts.plot(model_output_Var_1$sims.list$phi1, main = "Varianza 1 para Cadena de phi1", ylab = "phi1")
ts.plot(model_output_Var_1$sims.list$tau, main = "Varianza 1 para Cadena de tau", ylab = "tau")
ts.plot(1 / model_output_Var_1$sims.list$tau, main = "Varianza 1 para Cadena de sigma^2", ylab = "sigma^2")

# Varianza 10
ts.plot(model_output_Var_10$sims.list$phi1, main = "Varianza 10 para Cadena de phi1", ylab = "phi1")
ts.plot(model_output_Var_10$sims.list$tau, main = "Varianza 10 para Cadena de tau", ylab = "tau")
ts.plot(1 / model_output_Var_10$sims.list$tau, main = "Varianza 10 para Cadena de sigma^2", ylab = "sigma^2")

# Varianza 100
ts.plot(model_output_Var_100$sims.list$phi1, main = "Varianza 100 para Cadena de phi1", ylab = "phi1")
ts.plot(model_output_Var_100$sims.list$tau, main = "Varianza 100 para Cadena de tau", ylab = "tau")
ts.plot(1 / model_output_Var_100$sims.list$tau, main = "Varianza 100 para Cadena de sigma^2", ylab = "sigma^2")


#       Calidad del ajuste de un modelo
n <- data_list$n

mean_deviance_Var_1 <- model_output_Var_1$summary["deviance", "mean"]
mean_deviance_Var_10 <- model_output_Var_10$summary["deviance", "mean"]
mean_deviance_Var_100 <- model_output_Var_100$summary["deviance", "mean"]
deviance_at_mean_Var_1 <- model_output_Var_1$summary["deviance", "50%"]
deviance_at_mean_Var_10 <- model_output_Var_10$summary["deviance", "50%"]
deviance_at_mean_Var_100 <- model_output_Var_100$summary["deviance", "50%"]
p_DIC_Var_1 <- mean_deviance_Var_1 - deviance_at_mean_Var_1
p_DIC_Var_10 <- mean_deviance_Var_10 - deviance_at_mean_Var_10
p_DIC_Var_100 <- mean_deviance_Var_100 - deviance_at_mean_Var_100
DIC_Var_1 <- mean_deviance_Var_1 + p_DIC_Var_1
DIC_Var_10 <- mean_deviance_Var_10 + p_DIC_Var_10
DIC_Var_100 <- mean_deviance_Var_100 + p_DIC_Var_100
EAIC_Var_1 <- mean_deviance_Var_1 + 2 * p_DIC_Var_1
EAIC_Var_10 <- mean_deviance_Var_10 + 2 * p_DIC_Var_10
EAIC_Var_100 <- mean_deviance_Var_100 + 2 * p_DIC_Var_100
EBIC_Var_1 <- mean_deviance_Var_1 + log(n) * p_DIC_Var_1
EBIC_Var_10 <- mean_deviance_Var_10 + log(n) * p_DIC_Var_10
EBIC_Var_100 <- mean_deviance_Var_100 + log(n) * p_DIC_Var_100
pred_Var_1 <- data_list$y * model_output_Var_1$mean$phi1
pred_Var_10 <- data_list$y * model_output_Var_10$mean$phi1
pred_Var_100 <- data_list$y * model_output_Var_100$mean$phi1
mse_Var_1 <- mean((data_list$y - pred_Var_1)^2)
mape_Var_1 <- mean(abs((data_list$y - pred_Var_1) / data_list$y)) * 100
mse_Var_10 <- mean((data_list$y - pred_Var_10)^2)
mape_Var_10 <- mean(abs((data_list$y - pred_Var_10) / data_list$y)) * 100
mse_Var_100 <- mean((data_list$y - pred_Var_100)^2)
mape_Var_100 <- mean(abs((data_list$y - pred_Var_100) / data_list$y)) * 100



# Mostrar todas las métricas
cat("\n\n===== Calidad del Ajuste de Modelos =====\n")
cat("\n--- Modelo  ---\n")
cat("DIC_Var_1: ", DIC_Var_1, "\n")
cat("EAIC_Var_1: ", EAIC_Var_1, "\n")
cat("EBIC_Var_1: ", EBIC_Var_1, "\n")
cat("MSE_Var_1: ", mse_Var_1, "\n")
cat("MAPE_Var_1: ", mape_Var_1, "%\n")
cat("DIC_Var_10: ", DIC_Var_10, "\n")
cat("EAIC_Var_10: ", EAIC_Var_10, "\n")
cat("EBIC_Var_10: ", EBIC_Var_10, "\n")
cat("MSE_Var_10: ", mse_Var_10, "\n")
cat("MAPE_Var_10: ", mape_Var_10, "%\n")
cat("DIC_Var_100: ", DIC_Var_100, "\n")
cat("EAIC_Var_100: ", EAIC_Var_100, "\n")
cat("EBIC_Var_100: ", EBIC_Var_100, "\n")
cat("MSE_Var_100: ", mse_Var_100, "\n")
cat("MAPE_Var_100: ", mape_Var_100, "%\n")

# Cargar librerías necesarias
library(ggplot2)
library(gridExtra)
library(coda)

# Definir parámetros del modelo
parameters <- c("phi1", "tau", "sigma2")

# Histograma y Traceplots
histograms <- list()
traceplots <- list()

for (param in parameters) {
  if (!is.null(model_output_Var_100$sims.list[[param]])) {
    values <- model_output_Var_100$sims.list[[param]]
    
    # Histograma
    histograms[[param]] <- ggplot(data.frame(values = values), aes(x = values)) +
      geom_histogram(bins = 30, color = "black", fill = "skyblue", alpha = 0.7) +
      labs(title = paste("Histograma de", param), x = param, y = "Frecuencia") +
      theme_minimal()
    
    # Traceplot
    traceplots[[param]] <- ggplot(data.frame(Iteración = seq_along(values), Valor = values),
                                  aes(x = Iteración, y = Valor)) +
      geom_line(color = "blue", alpha = 0.7) +
      labs(title = paste("Traceplot de", param), x = "Iteración", y = param) +
      theme_minimal()
  }
}

# Subplots para histogramas
grid.arrange(
  grobs = histograms,
  ncol = 2,
  top = "Histogramas de los Parámetros Simulados (Modelo Varianza = 100)"
)

# Subplots para traceplots
grid.arrange(
  grobs = traceplots,
  ncol = 2,
  top = "Traceplots de los Parámetros Simulados (Modelo Varianza = 100)"
)

# ACF para cada parámetro
par(mfrow = c(1, length(parameters)), mar = c(4, 4, 4, 1))
for (param in parameters) {
  if (!is.null(model_output_Var_100$sims.list[[param]])) {
    acf_values <- model_output_Var_100$sims.list[[param]]
    acf(acf_values, main = paste("ACF de", param))
  }
}

# Diagnóstico de Gelman & Rubin
mcmc_samples <- as.mcmc.list(model_output_Var_100)
gelman_diag <- gelman.diag(mcmc_samples, multivariate = FALSE)
print(gelman_diag$psrf)

# Intervalos HDP al 95%
plots <- list()
for (param in parameters) {
  if (!is.null(model_output_Var_100$sims.list[[param]])) {
    values <- model_output_Var_100$sims.list[[param]]
    hpd <- HPDinterval(as.mcmc(values), prob = 0.95)
    hpd_low <- hpd[1]
    hpd_high <- hpd[2]
    
    # Gráfico con HDP
    plots[[param]] <- ggplot(data.frame(values = values), aes(x = values)) +
      geom_histogram(bins = 30, color = "black", fill = "skyblue", alpha = 0.7) +
      geom_vline(xintercept = hpd_low, color = "red", linetype = "dashed", size = 1.5) +
      geom_vline(xintercept = hpd_high, color = "red", linetype = "dashed", size = 1.5) +
      labs(
        title = paste("Distribución Posterior y HDP de", param),
        x = param,
        y = "Frecuencia"
      ) +
      theme_minimal()
  }
}

# Mostrar gráficos con HDP
grid.arrange(grobs = plots, ncol = 2, top = "Distribuciones Posteriores y HDP")

# Estimadores bayesianos
mean_phi1 <- mean(model_output_Var_100$sims.list$phi1)
mean_tau <- mean(model_output_Var_100$sims.list$tau)
median_phi1 <- median(model_output_Var_100$sims.list$phi1)
median_tau <- median(model_output_Var_100$sims.list$tau)

cat("Media de phi1:", mean_phi1, "\n")
cat("Media de tau:", mean_tau, "\n")
cat("Mediana de phi1:", median_phi1, "\n")
cat("Mediana de tau:", median_tau, "\n")

# Predicciones
phi1_samples <- model_output_Var_100$sims.list$phi1
tau_samples <- model_output_Var_100$sims.list$tau
n_samples <- length(phi1_samples)

# Inicializar predicciones
predictions <- matrix(NA, nrow = n_samples, ncol = 365)
predictions[, 1] <- tail(data_list$y, 1)  # Último valor observado
predictions[, 2] <- tail(data_list$y, 1)  # Repite para t=2

for (i in 1:n_samples) {
  for (t in 3:365) {
    predictions[i, t] <- rnorm(
      1,
      mean = predictions[i, t - 1] + phi1_samples[i] * (predictions[i, t - 1] - predictions[i, t - 2]),
      sd = sqrt(1 / tau_samples[i])
    )
  }
}

# Intervalos de confianza para predicciones
pred_intervals <- apply(predictions, 2, quantile, probs = c(0.025, 0.5, 0.975))

# Fechas para observados y predicciones
fechas_observadas <- as.Date(Datos$Fecha)
fechas_futuras <- seq(max(fechas_observadas) + 1, by = "day", length.out = 365)

plot_data <- data.frame(
  Fecha = c(fechas_observadas, fechas_futuras),
  Observado = c(Datos$Cierre_Ajustado, rep(NA, 365)),
  Mediana = c(rep(NA, length(Datos$Cierre_Ajustado)), pred_intervals[2, ]),
  Inferior = c(rep(NA, length(Datos$Cierre_Ajustado)), pred_intervals[1, ]),
  Superior = c(rep(NA, length(Datos$Cierre_Ajustado)), pred_intervals[3, ])
)

# Gráfico final
ggplot(plot_data, aes(x = Fecha)) +
  geom_line(aes(y = Observado), color = "black", size = 1) +
  geom_ribbon(aes(ymin = Inferior, ymax = Superior), fill = "skyblue", alpha = 0.5) +
  geom_line(aes(y = Mediana), color = "blue", size = 1) +
  labs(
    title = "Predicciones Posteriores para los Próximos 365 Días",
    x = "Fecha",
    y = "Cierre Ajustado"
  ) +
  theme_minimal()
