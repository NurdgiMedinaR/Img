
# cv_k_gam.R


library(mgcv)
library(dplyr)
library(purrr)
library(Metrics)  # para rmse()
library(ggplot2)


# Directorio de trabajo que contiene Nurgie.RData
#setwd("C:/Users/WINDOWS/Documents/MAD/PROFUNDIZACIÓN/DATOS_TESIS/MODELOS")

# Comprobar que si existe
#file.exists("Nurgie.RData")  # debería devolver TRUE

# Cargar el archivo
load("Nurgie.RData")



# Datos de entrenamiento
train_data5 <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)

# Valores de k a probar
k_values <- seq(40, 300, by = 20)


set.seed(123)
n  <- nrow(train_data5)
folds <- sample(rep(1:5, length.out = n))


cv_for_k <- function(k) {
  rmses <- map_dbl(1:5, function(f) {
    tr  <- train_data5[folds != f, ]
    val <- train_data5[folds == f, ]
    
   
    fit <- gam(
      log(Ha_Bosque_Deforestado + 1) ~
        s(Longitud, Latitud, k = k, bs = "ts") +
        Indice_Cuidado_Ambiental+
        Indice_Ecosistemas+Indice_Adaptabilidad+Porcentaje_AguasR_Tratadas+
        Vida_Util_Disposicion_RS+Personas_Afectadas_Desastres+
        Personas_Fallecidas_Desastres+Viviendas_Destruidas_Desastres+
        Viviendas_Averiadas_Desastres+Tasa_Homicidios+Tasa_Extorsiones+
        Tasa_Secuestros+Tasa_Lesiones_Personales+Tasa_Hurtos+Indice_Pobreza+
        Indice_Salud+Indice_Educacion+Indice_Pobreza_Multidimensional+IRCA+
        Cobertura_Educacion_Superior+Indice_Gobernanza+Indice_Fortaleza_Institucional+
        Indice_Participacion_Ciudadana+Actualizacion_Catastro_Urbano+
        Actualizacion_Catastro_Rural+Tipo_Disposicion_Final_RS+
        Pertenencia_Asociacion_Municipios+Recaudo_Impuesto_Predial+
        Participacion_Recursos_Publicos+Indice_Productividad_Economica+
        Indice_Competitividad+Indice_Complementariedad_Economica+
        Valor_Agregado_sin_Extractivas,
      data   = tr,
      method = "GCV.Cp"
    )
    # Predecir y calcular RMSE en escala original
    preds <- exp(predict(fit, newdata = val))
    rmse(val$Ha_Bosque_Deforestado, preds)
  })
  tibble(k = k,    mean_rmse = mean(rmses))
}


# CV para cada k

cv_results <- map_df(k_values, cv_for_k)


# Resultados y el mejor k
print(cv_results)
best_k <- cv_results$k[which.min(cv_results$mean_rmse)]
cat("Mejor k según CV (mínimo RMSE):", best_k, "\n")



# Gráfica RMSE vs k con el codo 
k_gam <- ggplot(cv_results, aes(x = k, y = mean_rmse)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "steelblue", size = 2) +
  labs(
    x     = "Número de nodos (d)",
    y     = "RMSE (CV 5-fold)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5)  # Centrar el título
  )

k_gam


ggsave("k_gam.png", plot = k_gam, width = 7, height = 5, dpi = 300)




