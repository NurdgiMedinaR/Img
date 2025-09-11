

###### Modelo 1: Red Neuronal MLP) ######
#############################################

library(nnet)
library(Metrics)
library(dplyr)
library(caret)


load("Nurgie.RData")


#Partición train y test
train_data <- dataSar %>% filter(Anio >= 2010, Anio <= 2018)
test_data  <- dataSar %>% filter(Anio >= 2019, Anio <= 2022)


# Definir variables (son las mismas del modelo SARAR 1

formula_nn <- Ha_Bosque_Deforestado ~ Indice_Cuidado_Ambiental + Indice_Ecosistemas +
  Indice_Adaptabilidad + Porcentaje_AguasR_Tratadas + Vida_Util_Disposicion_RS +
  Personas_Afectadas_Desastres + Personas_Fallecidas_Desastres +Viviendas_Destruidas_Desastres+
  Viviendas_Averiadas_Desastres + Tasa_Homicidios + Tasa_Extorsiones + Tasa_Secuestros + 
  Tasa_Lesiones_Personales + Tasa_Hurtos + Indice_Pobreza + Indice_Salud + Indice_Educacion + 
  Indice_Pobreza_Multidimensional + IRCA + Cobertura_Educacion_Superior + Indice_Gobernanza + 
  Indice_Fortaleza_Institucional + Indice_Participacion_Ciudadana + Actualizacion_Catastro_Urbano +
  Actualizacion_Catastro_Rural + Tipo_Disposicion_Final_RS + Pertenencia_Asociacion_Municipios +
  Recaudo_Impuesto_Predial + Participacion_Recursos_Publicos + Indice_Productividad_Economica + 
  Indice_Competitividad + Indice_Complementariedad_Economica + Valor_Agregado_sin_Extractivas


# Preprocesamiento: escalar todas las variables predictoras
pred_vars <- all.vars(formula_nn)[-1]


pp <- preProcess(train_data[, pred_vars], method = c("center","scale"))
train_s <- train_data
train_s[, pred_vars] <- predict(pp, train_data[, pred_vars])
test_s  <- test_data
test_s[, pred_vars]  <- predict(pp, test_data[, pred_vars])

# Ajustar la red
set.seed(123)
nn_model <- nnet(
  formula = formula_nn,
  data    = train_s,
  size    = 5,
  linout  = TRUE,
  maxit   = 500,
  trace   = FALSE
)


# Predicciones y métricas en Train
pred_train <- predict(nn_model, newdata = train_s)
y_train    <- train_data$Ha_Bosque_Deforestado
#y_train_adj<- ifelse(y_train == 0, 1, y_train)

MSE_train  <- mean((y_train - pred_train)^2)
RMSE_train <- sqrt(MSE_train)
MAE_train  <- mean(abs(y_train - pred_train))
R2_train   <- cor(y_train, pred_train, use = "complete.obs")^2

cat("=== MÉTRICAS TRAIN ===\n",
    sprintf("MSE:   %.4f\n", MSE_train),
    sprintf("RMSE:  %.4f\n", RMSE_train),
    sprintf("MAE:   %.4f\n", MAE_train),
    sprintf("R²:    %.4f\n\n", R2_train)
)

# Predicciones y métricas en Test
pred_test <- predict(nn_model, newdata = test_s)
y_test    <- test_data$Ha_Bosque_Deforestado
#y_test_adj<- ifelse(y_test == 0, 1, y_test)

MSE_test  <- mean((y_test - pred_test)^2)
RMSE_test <- sqrt(MSE_test)
MAE_test  <- mean(abs(y_test - pred_test))
R2_test   <- cor(y_test, pred_test, use = "complete.obs")^2

cat("=== MÉTRICAS TEST ===\n",
    sprintf("MSE:   %.4f\n", MSE_test),
    sprintf("RMSE:  %.4f\n", RMSE_test),
    sprintf("MAE:   %.4f\n", MAE_test),
    sprintf("R²:    %.4f\n", R2_test)
)



#Gráfica comparativa train y test

# Construir el data.frame combinado 

df_both <- bind_rows(
  train_data %>%
    transmute(
      Set      = "Train",
      Real     = Ha_Bosque_Deforestado,
      Predicho = pred_train
    ),
  test_data %>%
    transmute(
      Set      = "Test",
      Real     = Ha_Bosque_Deforestado,
      Predicho = pred_test
    )
) %>%

  
# Se convierte Set en factor con el orden train-test
mutate(Set = factor(Set, levels = c("Train", "Test")))


modelo_nn_1 <- ggplot(df_both, aes(x = Real, y = Predicho, color =  Set)) +
  geom_point(alpha = 0.5, size = 1.8) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  facet_wrap(~ Set, scales = "free", nrow = 1) +
  scale_color_manual(values = c("Train" = "dodgerblue3", "Test" = "orange1")) +
  labs(
    title    = "Real vs. Predicción",
    subtitle = "Modelo 1 de Red Neuronal (MLP)",
    x        = "Hectáreas de Bosque Deforestado (real)",
    y        = "Predicción del modelo (ha)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "none"
  )

modelo_nn_1

#ggsave("modelo_nn_1.png", plot = modelo_nn_1, width = 7, height = 5, dpi = 300)






######
# Los resultados de la red neuronal muestran que el modelo carece de capacidad explicativa y 
#predictiva sobre la deforestación municipal. Con un MSE de 11.65 y un RMSE de 3.41 hectáreas, 
#el error medio cuadrático indica que las predicciones suelen desviarse en más de tres hectáreas,
#lo cual es significativo dado el rango de la variable. El MAE de 0.63 revela que, aunque los 
#errores absolutos medios son menores, existen valores atípicos que inflan la MSE. El MAPE 
#supera el 2700 %, incluso tras ajustar ceros a uno, lo que evidencia la inadecuación de esta 
#métrica cuando muchos municipios presentan deforestación casi nula. Finalmente, un R² de apenas
#0.22 implica que la red neuronal solo explica el 22 % de la variabilidad observada en los datos
#de prueba, muy por debajo de un umbral razonable para modelos predictivos en ciencias ambientales.
#Para mejorar el desempeño, se recomienda en primer lugar transformar la variable objetivo 
#mediante una escala logarítmica (por ejemplo, modelar log(1 + Ha_Bosque_Deforestado)) y luego 
#revertir la transformación con exp(pred) − 1, lo que suele estabilizar la varianza y reducir el
#impacto de valores extremos. Asimismo, conviene incrementar la complejidad de la red (más nodos
#y capas) y aplicar regularización (p. ej. decay en nnet o dropout en keras), ajustando estos 
#hiperparámetros mediante validación cruzada para minimizar el RMSE o el MAE. Dado el marcado 
#componente espacial de la deforestación, podría resultar útil incorporar explícitamente latitud
#y longitud como términos no lineales o pasar a arquitecturas que capten patrones espaciales más
#ricos.
##########


###### MODELO 2: RED NEURONAL - Con Grid Search -######
######################################################

# ibrerías 
library(tidyverse)
library(caret)
library(nnet)
library(Metrics)


# Partición train y test
set.seed(123)
train_data2 <- dataSar %>% 
  filter(Anio >= 2010, Anio <= 2018) %>% 
  mutate(logY = log1p(Ha_Bosque_Deforestado))
test_data2  <- dataSar %>% 
  filter(Anio >= 2019, Anio <= 2022)

# Fórmula con log-target, incluyendo latitud y longitud
formula_nn <- as.formula(paste(
  "logY ~ Longitud + Latitud +",
  paste(
    c("Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad",
      "Porcentaje_AguasR_Tratadas","Vida_Util_Disposicion_RS",
      "Personas_Afectadas_Desastres","Personas_Fallecidas_Desastres",
      "Viviendas_Destruidas_Desastres","Viviendas_Averiadas_Desastres",
      "Tasa_Homicidios","Tasa_Extorsiones","Tasa_Secuestros",
      "Tasa_Lesiones_Personales","Tasa_Hurtos","Indice_Pobreza",
      "Indice_Salud","Indice_Educacion","Indice_Pobreza_Multidimensional",
      "IRCA","Cobertura_Educacion_Superior","Indice_Gobernanza",
      "Indice_Fortaleza_Institucional","Indice_Participacion_Ciudadana",
      "Actualizacion_Catastro_Urbano","Actualizacion_Catastro_Rural",
      "Tipo_Disposicion_Final_RS","Pertenencia_Asociacion_Municipios",
      "Recaudo_Impuesto_Predial","Participacion_Recursos_Publicos",
      "Indice_Productividad_Economica","Indice_Competitividad",
      "Indice_Complementariedad_Economica","Valor_Agregado_sin_Extractivas"),
    collapse = " + "
  )
))


# Configuración de CV para tuning de size y decay
ctrl2 <- trainControl(method = "cv", number = 5, summaryFunction = defaultSummary)
tune_grid2 <- expand.grid(size  = c(5, 10, 15), decay = c(1e-4, 1e-3, 1e-2))


# Entrenamiento con pre-procesado (centrado y escalado)
set.seed(123)
nn_caret2 <- caret::train(
  formula_nn,
  data       = train_data2,
  method     = "nnet",
  linout     = TRUE,
  trace      = FALSE,
  maxit      = 500,
  preProcess = c("center","scale"),
  tuneGrid   = tune_grid2,
  trControl  = ctrl2,
  metric     = "RMSE"
)

print(nn_caret2)   # -> revisa el mejor size/decay según RMSE en validación


# Predicciones y métricas en TRAIN
pred_log_train2 <- predict(nn_caret2, newdata = train_data2)
pred_train2   <- expm1(pred_log_train2)
y_train2        <- train_data2$Ha_Bosque_Deforestado
#y_train_adj    <- ifelse(y_train == 0, 1, y_train)

mse_train2  <- mean((y_train2 - pred_train2)^2)
rmse_train2 <- sqrt(mse_train2)
mae_train2  <- mean(abs(y_train2 - pred_train2))
r2_train2   <- cor(y_train2, pred_train2)^2

# Predicciones y métricas en TEST
pred_log_test2 <- predict(nn_caret2, newdata = test_data2)
pred_test2     <- expm1(pred_log_test2)
y_test2        <- test_data2$Ha_Bosque_Deforestado
#y_test_adj    <- ifelse(y_test == 0, 1, y_test)

mse_test2  <- mean((y_test2 - pred_test2)^2)
rmse_test2 <- sqrt(mse_test2)
mae_test2  <- mean(abs(y_test2 - pred_test2))
r2_test2   <- cor(y_test2, pred_test2)^2

# Tabla de métricas
metrics_df2 <- tibble(
  Conjunto = c("Train", "Test"),
  MSE2      = round(c(mse_train2,  mse_test2),  4),
  RMSE2     = round(c(rmse_train2, rmse_test2), 4),
  MAE2      = round(c(mae_train2,  mae_test2),  4),
  R2_2      = round(c(r2_train2,   r2_test2),   4)
)

print(metrics_df2)


# Construir el data.frame combinado 
df_both2 <- bind_rows(
  train_data2 %>%
    transmute(
      Set      = "Train",
      Real     = Ha_Bosque_Deforestado,
      Predicho = pred_train2
    ),
  test_data2 %>%
    transmute(
      Set      = "Test",
      Real     = Ha_Bosque_Deforestado,
      Predicho = pred_test2
    )
) %>%


mutate(Set = factor(Set, levels = c("Train","Test")))



modelo_nn_2 <- ggplot(df_both2, aes(x = Real, y = Predicho, color = Set)) +
  geom_point(alpha = 0.5, size = 1.8) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  facet_wrap(~ Set, nrow = 1, scales = "free") +
  scale_color_manual(values = c("Train" = "dodgerblue3", "Test" = "orange1"), guide  = FALSE) +
  labs(
    title    = "Real vs. Predicción",
    subtitle = "Modelo 2 Red Neuronal (MLP)",
    x        = "Hectáreas de Bosque Deforestado (real)",
    y        = "Predicción del modelo (ha)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text    = element_text(face = "bold")
  )



modelo_nn_2


#ggsave("modelo_nn_2.png", plot = modelo_nn_2, width = 7, height = 5, dpi = 300)




###### MODELO 3: RED NEURONAL - Con Grid Search, nnet y avNNet -######
######################################################


#Librerías
library(tidyverse)
library(caret)
library(nnet)
library(Metrics)



# Partición y transformación de Y
set.seed(123)
train_data3 <- dataSar %>% 
  filter(Anio >= 2010, Anio <= 2018) %>% 
  mutate(logY = log1p(Ha_Bosque_Deforestado))
test_data3  <- dataSar %>% 
  filter(Anio >= 2019, Anio <= 2022)

# Fórmula (incluye Longitud/Latitud)
preds <- c("Longitud","Latitud",
           "Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad",
           "Porcentaje_AguasR_Tratadas","Vida_Util_Disposicion_RS",
           "Personas_Afectadas_Desastres","Personas_Fallecidas_Desastres",
           "Viviendas_Destruidas_Desastres","Viviendas_Averiadas_Desastres",
           "Tasa_Homicidios","Tasa_Extorsiones","Tasa_Secuestros",
           "Tasa_Lesiones_Personales","Tasa_Hurtos",
           "Indice_Pobreza","Indice_Salud","Indice_Educacion",
           "Indice_Pobreza_Multidimensional","IRCA",
           "Cobertura_Educacion_Superior","Indice_Gobernanza",
           "Indice_Fortaleza_Institucional","Indice_Participacion_Ciudadana",
           "Actualizacion_Catastro_Urbano","Actualizacion_Catastro_Rural",
           "Tipo_Disposicion_Final_RS","Pertenencia_Asociacion_Municipios",
           "Recaudo_Impuesto_Predial","Participacion_Recursos_Publicos",
           "Indice_Productividad_Economica","Indice_Competitividad",
           "Indice_Complementariedad_Economica","Valor_Agregado_sin_Extractivas")

formula_nn <- as.formula(
  paste("logY ~", paste(preds, collapse = " + "))
)

# Control de entrenamiento con Repeated-CV
ctrl3 <- trainControl(
  method        = "repeatedcv",
  number        = 5,
  repeats       = 3,
  summaryFunction = defaultSummary,
  savePredictions = "final"
)

## Entrenar con nnet 

# Malla de tuning nnet

tune_grid_nnet <- expand.grid(
  size  = c(5, 10, 15),
  decay = c(1e-4, 1e-3, 1e-2)
)


set.seed(123)
nn_fit <- caret::train(
  formula_nn,
  data       = train_data3,
  method     = "nnet",
  linout     = TRUE,
  trace      = FALSE,
  maxit      = 500,
  preProcess = c("center","scale"),
  tuneGrid   = tune_grid_nnet,
  trControl  = ctrl3,
  metric     = "RMSE"
)

print(nn_fit)  # mejores size / decay



# Entrenar con avNNet
# Malla de Tuning avNNet

tune_grid_av <- expand.grid(
  size  = c(5, 10, 15),       # número de neuronas en la capa oculta
  decay = c(1e-4, 1e-3, 1e-2),# penalización L2
  bag   = c(TRUE)             # TRUE=usar bagging; si quieres probar sin bagging, añade FALSE
)

# (Opcional) Ensemble con avNNet
set.seed(123)

av_fit <- caret::train(
  formula_nn,
  data       = train_data3,
  method     = "avNNet",
  linout     = TRUE,
  trace      = FALSE,
  maxit      = 500,
  preProcess = c("center","scale"),
  tuneGrid   = tune_grid_av,
  trControl  = ctrl3,     # control de CV de 5 folds
  metric     = "RMSE",
  repeats    = 5         # cantidad de redes en el ensemble
)

print(av_fit)


# Predicciones y métricas

calc_metrics <- function(model,  df,  label) {
  pred_log <- predict(model, newdata = df)
  pred     <- expm1(pred_log)
  y_true   <- df$Ha_Bosque_Deforestado
  mse      <- mean((y_true - pred)^2)
  rmse     <- sqrt(mse)
  mae      <- mean(abs(y_true - pred))
  r2       <- cor(y_true, pred, use="complete.obs")^2
  tibble(
    Modelo  = label,
    Conjunto= c("Train","Test"),
    MSE     = c(mse, mean((test_data3$Ha_Bosque_Deforestado - 
                             expm1(predict(model, newdata=test_data3)))^2)),
    RMSE    = c(rmse, sqrt(mean((test_data3$Ha_Bosque_Deforestado - 
                                   expm1(predict(model, newdata=test_data3)))^2))),
    MAE     = c(mae, mean(abs(test_data3$Ha_Bosque_Deforestado - 
                                expm1(predict(model, newdata=test_data3))))),
    R2      = c(r2, cor(test_data3$Ha_Bosque_Deforestado,
                        expm1(predict(model, newdata=test_data3)))^2)
  ) %>%
    mutate(across(MSE:R2, ~ round(.x, 4)))
}

# Combinar métricas de ambos modelos
metrics_df <- bind_rows(
  calc_metrics(nn_fit, train_data3, "nnet"),
  calc_metrics(av_fit,    train_data3, "avNNet")
)

print(metrics_df)



###### Modelo 4 RED NEURONAL - Con Grid Search y PCA (pca = 2) caret ######
######################################################

# Librerías
library(tidyverse)
library(caret)
library(nnet)
library(Metrics)


load("Nurgie.RData")

# Partición train y test
set.seed(123)

train_data4 <- dataSar %>%
  filter(Anio >= 2010, Anio <= 2018) %>%
  mutate(logY = log1p(Ha_Bosque_Deforestado))

test_data4 <- dataSar %>%
  filter(Anio >= 2019, Anio <= 2022)

# 3. Vector de predictores originales
preds4 <- c("Longitud","Latitud",
           "Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad",
           "Porcentaje_AguasR_Tratadas","Vida_Util_Disposicion_RS",
           "Personas_Afectadas_Desastres","Personas_Fallecidas_Desastres",
           "Viviendas_Destruidas_Desastres","Viviendas_Averiadas_Desastres",
           "Tasa_Homicidios","Tasa_Extorsiones","Tasa_Secuestros",
           "Tasa_Lesiones_Personales","Tasa_Hurtos",
           "Indice_Pobreza","Indice_Salud","Indice_Educacion",
           "Indice_Pobreza_Multidimensional","IRCA",
           "Cobertura_Educacion_Superior","Indice_Gobernanza",
           "Indice_Fortaleza_Institucional","Indice_Participacion_Ciudadana",
           "Actualizacion_Catastro_Urbano","Actualizacion_Catastro_Rural",
           "Tipo_Disposicion_Final_RS","Pertenencia_Asociacion_Municipios",
           "Recaudo_Impuesto_Predial","Participacion_Recursos_Publicos",
           "Indice_Productividad_Economica","Indice_Competitividad",
           "Indice_Complementariedad_Economica","Valor_Agregado_sin_Extractivas")

# Control de entrenamiento
ctrl4 <- trainControl(
  method           = "repeatedcv",
  number           = 5,
  repeats          = 3,
  summaryFunction  = defaultSummary,
  savePredictions  = "final"
)

# Malla de tuning para nnet
tune_grid4 <- expand.grid(
  size  = c(5, 10, 15),
  decay = c(1e-4, 1e-3, 1e-2)
)

# Entrenamiento con PCA integrado (2 componentes)
set.seed(123)

nn_fit_pca <- train(
  logY ~ ., 
  data       = train_data4 %>% select(logY, all_of(preds4)),
  method     = "nnet",
  linout     = TRUE,
  trace      = FALSE,
  maxit      = 500,
  preProcess = c("center", "scale", "pca"),
  pcaComp    = 2,                        # cambiar número de componentes
  tuneGrid   = tune_grid4,
  trControl  = ctrl4,
  metric     = "RMSE"
)

print(nn_fit_pca)


# Predicción y métricas en TRAIN
pred_log_train4 <- predict(nn_fit_pca,
                          newdata = train_data4 %>% select(all_of(preds4)))
pred_train4 <- expm1(pred_log_train4)
y_train4    <- train_data4$Ha_Bosque_Deforestado
# Evitar división por cero si hubiera ceros
#y_train_adj <- ifelse(y_train == 0, 1, y_train)

mse_train4  <- mean((y_train4 - pred_train4)^2)
rmse_train4 <- sqrt(mse_train4)
mae_train4  <- mean(abs(y_train4 - pred_train4))
r2_train4   <- cor(y_train4, pred_train4)^2


# Predicción y métricas en TEST
pred_log_test4 <- predict(nn_fit_pca,
                         newdata = test_data4 %>% select(all_of(preds4)))
pred_test4 <- expm1(pred_log_test4)
y_test4    <- test_data4$Ha_Bosque_Deforestado
#y_test_adj <- ifelse(y_test == 0, 1, y_test)

mse_test4  <- mean((y_test4 - pred_test4)^2)
rmse_test4 <- sqrt(mse_test4)
mae_test4  <- mean(abs(y_test4 - pred_test4))
r2_test4   <- cor(y_test4, pred_test4)^2

# Mostrar resultados (4 decimales)
cat("=== MÉTRICAS TRAIN ===\n",
    sprintf("MSE:   %.4f\n", mse_train4),
    sprintf("RMSE:  %.4f\n", rmse_train4),
    sprintf("MAE:   %.4f\n", mae_train4),
    sprintf("R²:    %.4f\n\n", r2_train4))

cat("=== MÉTRICAS TEST ===\n",
    sprintf("MSE:   %.4f\n", mse_test4),
    sprintf("RMSE:  %.4f\n", rmse_test4),
    sprintf("MAE:   %.4f\n", mae_test4),
    sprintf("R²:    %.4f\n", r2_test4))

################



###### Modelo 4 RED NEURONAL - Con Grid Search y PCA (pca = 5) caret ######
######################################################

# Librerías
library(tidyverse)
library(caret)
library(nnet)
library(Metrics)


load("Nurgie.RData")

# Partición train y test
set.seed(123)

train_data5 <- dataSar %>%
  filter(Anio >= 2010, Anio <= 2018) %>%
  mutate(logY = log1p(Ha_Bosque_Deforestado))

test_data5 <- dataSar %>%
  filter(Anio >= 2019, Anio <= 2022)

# 3. Vector de predictores originales
preds5 <- c("Longitud","Latitud",
            "Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad",
            "Porcentaje_AguasR_Tratadas","Vida_Util_Disposicion_RS",
            "Personas_Afectadas_Desastres","Personas_Fallecidas_Desastres",
            "Viviendas_Destruidas_Desastres","Viviendas_Averiadas_Desastres",
            "Tasa_Homicidios","Tasa_Extorsiones","Tasa_Secuestros",
            "Tasa_Lesiones_Personales","Tasa_Hurtos",
            "Indice_Pobreza","Indice_Salud","Indice_Educacion",
            "Indice_Pobreza_Multidimensional","IRCA",
            "Cobertura_Educacion_Superior","Indice_Gobernanza",
            "Indice_Fortaleza_Institucional","Indice_Participacion_Ciudadana",
            "Actualizacion_Catastro_Urbano","Actualizacion_Catastro_Rural",
            "Tipo_Disposicion_Final_RS","Pertenencia_Asociacion_Municipios",
            "Recaudo_Impuesto_Predial","Participacion_Recursos_Publicos",
            "Indice_Productividad_Economica","Indice_Competitividad",
            "Indice_Complementariedad_Economica","Valor_Agregado_sin_Extractivas")

# Control de entrenamiento
ctrl5 <- trainControl(
  method           = "repeatedcv",
  number           = 5,
  repeats          = 3,
  summaryFunction  = defaultSummary,
  savePredictions  = "final"
)

# Malla de tuning para nnet
tune_grid5 <- expand.grid(
  size  = c(5, 10, 15),
  decay = c(1e-4, 1e-3, 1e-2)
)

# Entrenamiento con PCA integrado (5 componentes)
set.seed(123)

nn_fit_pca5 <- train(
  logY ~ ., 
  data       = train_data5 %>% select(logY, all_of(preds5)),
  method     = "nnet",
  linout     = TRUE,
  trace      = FALSE,
  maxit      = 500,
  preProcess = c("center", "scale", "pca"),
  pcaComp    = 5,                        # cambiar número de componentes
  tuneGrid   = tune_grid5,
  trControl  = ctrl5,
  metric     = "RMSE"
)

print(nn_fit_pca5)


# Predicción y métricas en TRAIN
pred_log_train5 <- predict(nn_fit_pca5,
                           newdata = train_data5 %>% select(all_of(preds5)))
pred_train5 <- expm1(pred_log_train5)
y_train5    <- train_data5$Ha_Bosque_Deforestado
# Evitar división por cero si hubiera ceros
#y_train_adj <- ifelse(y_train == 0, 1, y_train)

mse_train5  <- mean((y_train5 - pred_train5)^2)
rmse_train5 <- sqrt(mse_train5)
mae_train5  <- mean(abs(y_train5 - pred_train5))
r2_train5   <- cor(y_train5, pred_train5)^2


# Predicción y métricas en TEST
pred_log_test5 <- predict(nn_fit_pca5,
                          newdata = test_data5 %>% select(all_of(preds5)))
pred_test5 <- expm1(pred_log_test5)
y_test5    <- test_data5$Ha_Bosque_Deforestado
#y_test_adj <- ifelse(y_test == 0, 1, y_test)

mse_test5  <- mean((y_test5 - pred_test5)^2)
rmse_test5 <- sqrt(mse_test5)
mae_test5  <- mean(abs(y_test5 - pred_test5))
r2_test5   <- cor(y_test5, pred_test5)^2

# Mostrar resultados (4 decimales)
cat("=== MÉTRICAS TRAIN ===\n",
    sprintf("MSE:   %.4f\n", mse_train5),
    sprintf("RMSE:  %.4f\n", rmse_train5),
    sprintf("MAE:   %.4f\n", mae_train5),
    sprintf("R²:    %.4f\n\n", r2_train5))

cat("=== MÉTRICAS TEST ===\n",
    sprintf("MSE:   %.4f\n", mse_test5),
    sprintf("RMSE:  %.4f\n", rmse_test5),
    sprintf("MAE:   %.4f\n", mae_test5),
    sprintf("R²:    %.4f\n", r2_test))




########################
# 10. Gráfica comparativa Train vs Test
df_both4 <- bind_rows(
  train_data4 %>%
    transmute(
      Set      = "Train",
      Real     = Ha_Bosque_Deforestado,
      Predicho = pred_train4
    ),
  test_data4 %>%
    transmute(
      Set      = "Test",
      Real     = Ha_Bosque_Deforestado,
      Predicho = pred_test4
    )
) %>%
  mutate(Set = factor(Set, levels = c("Train","Test")))

ggplot(df_both4, aes(x = Real, y = Predicho, color = Set)) +
  geom_point(alpha = 0.6, size = 1.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  facet_wrap(~ Set, nrow = 1, scales = "free") +
  scale_color_manual(values = c(Train = "dodgerblue3", Test = "orange1")) +
  labs(
    title = "Real vs. Predicción (Train y Test)",
    x     = "Ha Bosque Deforestado (real)",
    y     = "Predicción (ha)",
    color = "Conjunto"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(hjust = 0.5),
    legend.position = "none"
  )


