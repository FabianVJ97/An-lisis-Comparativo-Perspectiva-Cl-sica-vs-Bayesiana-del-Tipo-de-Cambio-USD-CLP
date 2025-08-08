# Análisis Comparativo: Perspectiva Clásica vs Bayesiana del Tipo de Cambio USD/CLP
Este proyecto presenta un análisis comparativo entre dos enfoques estadísticos para modelar el tipo de cambio USD/CLP:
- Perspectiva Clásica: Modelo ARIMA ajustado mediante máxima verosimilitud.
- Perspectiva Bayesiana: Modelo ARIMA equivalente estimado mediante inferencia bayesiana usando OpenBUGS.
El objetivo es evaluar las diferencias en estimación, predicción e interpretación entre ambos enfoques, así como sus implicancias prácticas para el análisis financiero.

## Objetivos del Proyecto
- Comparar el desempeño predictivo de los modelos ARIMA clásico y bayesiano.
- Analizar las diferencias en el tratamiento de la incertidumbre.
- Evaluar ventajas y desventajas de cada perspectiva en contextos financieros.

## Datos Utilizados
- Serie temporal: Tipo de cambio nominal USD/CLP.
- Fuente: Yahoo Finance
- Frecuencia: Diaria.
Periodo de estudio: (indicar periodo exacto, por ejemplo en este caso: 1-12-2023 hasta 31-12-2024)

# Metodología
## Modelo Clásico (ARIMA)
- Implementado en R usando el paquete forecast.
- Selección de órdenes mediante AIC y análisis de residuos.
- Estimación por máxima verosimilitud.

## Modelo Bayesiano
- Especificación equivalente al ARIMA clásico.
- Implementación en OpenBUGS vía R2OpenBUGS.
- Priors no informativos para parámetros AR, MA y varianza.
- Estimación mediante MCMC con diagnóstico de convergencia (Gelman-Rubin, trazas, autocorrelación).

# Resultados
- Comparación de métricas: RMSE, MAE, log-verosimilitud, DIC.
- Análisis gráfico: predicciones puntuales, intervalos de confianza/predicción y densidades posteriores.

## Discusión sobre la incertidumbre en estimaciones:
- Clásico -> Intervalos de confianza basados en supuestos asintóticos.
- Bayesiano -> Intervalos creíbles directamente obtenidos de la distribución posterior.
