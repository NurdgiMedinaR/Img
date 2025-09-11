
#### GAM 4 ####
###############

library(mgcv)
library(readr)
library(stargazer)
library(openxlsx)
library(spdep)
library(viridis)
library(tidyverse)

load("Nurgie.RData")

train_data4 <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data4 <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)


# Se eliminan variables con p > 0.10:
# Indice_Educacion


modelo4 = gam(log(Ha_Bosque_Deforestado+1)~s(Longitud,Latitud, k=120)+Indice_Cuidado_Ambiental+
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
                Valor_Agregado_sin_Extractivas, data=train_data4)


plot(modelo4)
summary(modelo4)
#gam.check(modelo4)


# Predicciones

# Predicciones y métricas en TRAIN
train_data4 <- train_data4 %>%
  mutate(
    pred_log   = predict(modelo4, newdata = .),
    pred_gam   = expm1(pred_log),                  # retransformar
    y_true     = Ha_Bosque_Deforestado
  )

mse_train  <- mean((train_data4$y_true - train_data4$pred_gam)^2)
rmse_train <- sqrt(mse_train)
mae_train  <- mean(abs(train_data4$y_true - train_data4$pred_gam))
r2_train   <- cor(train_data4$y_true, train_data4$pred_gam)^2



# Predicciones y métricas en TEST
test_data4 <- test_data4 %>%
  mutate(
    pred_log = predict(modelo4, newdata = .),
    pred_gam = expm1(pred_log),
    y_true   = Ha_Bosque_Deforestado
  )

mse_test  <- mean((test_data4$y_true - test_data4$pred_gam)^2)
rmse_test <- sqrt(mse_test)
mae_test  <- mean(abs(test_dat4$y_true - test_data4$pred_gam))
r2_test   <- cor(test_data4$y_true, test_data4$pred_gam)^2


# Resultados

cat("=== MÉTRICAS TRAIN ===\n",
    sprintf("MSE:   %.4f\n", mse_train),
    sprintf("RMSE:  %.4f\n", rmse_train),
    sprintf("MAE:   %.4f\n", mae_train),
    sprintf("R²:    %.4f\n\n", r2_train)
)

cat("=== MÉTRICAS TEST ===\n",
    sprintf("MSE:   %.4f\n", mse_test),
    sprintf("RMSE:  %.4f\n", rmse_test),
    sprintf("MAE:   %.4f\n", mae_test),
    sprintf("R²:    %.4f\n", r2_test)
)





vis.gam(modelo4, view=c("Longitud","Latitud"),
        color = "terrain",
        type="response",ticktype = "detailed",theta=120,phi=30)

qq.gam(modelo4,rep=100,level=0.99,pch=19,cex=.2)
par(mfrow=c(2,2))
gam.check(modelo4)


df_sf4 <- st_as_sf(dataSar, coords = c("Longitud","Latitud"), crs = st_crs(municipios))


bbox4 <- st_bbox(df_sf4)  # Limites del dataframe original de puntos
grd4 <- expand.grid(Longitud= seq(bbox2["xmin"], bbox2["xmax"], by = 0.02),
                    Latitud = seq(bbox2["ymin"], bbox2["ymax"], by = 0.02))



# Convertir el grid a un objeto sf
grd_sf4 <- st_as_sf(grd4, coords = c("Longitud","Latitud"), crs = st_crs(municipios))


# Suponiendo que tienes un modelo GAM llamado "modelo_gam"

grd_sf4 <- grd_sf4 %>% 
  mutate(Indice_Cuidado_Ambiental=1,
         Indice_Ecosistemas=1,
         Indice_Adaptabilidad=1,
         Porcentaje_AguasR_Tratadas=1,
         Vida_Util_Disposicion_RS=1,
         Personas_Afectadas_Desastres=1,
         Personas_Fallecidas_Desastres=1,
         Tasa_Homicidios=1,
         Tasa_Lesiones_Personales=1,
         Tasa_Hurtos=1,Indice_Pobreza=1,
         Indice_Salud=1,Indice_Educacion=1,
         Indice_Pobreza_Multidimensional=1,
         Indice_Fortaleza_Institucional=1,
         Actualizacion_Catastro_Urbano=1,
         Actualizacion_Catastro_Rural=1,
         Tipo_Disposicion_Final_RS=1,
         Recaudo_Impuesto_Predial=1,
         Indice_Productividad_Economica=1,
         Indice_Complementariedad_Economica=1,
         Valor_Agregado_sin_Extractivas=1,
         Longitud=st_coordinates(grd_sf4)[,1],
         Latitud=st_coordinates(grd_sf4)[,2])


### Muy demorado
## Tomate un cafC)
grd_sf4$predicted_HA <- predict(modelo4, newdata = grd_sf4, type = "response")


grd_s1 <- apply(st_intersects(grd_sf4, municipios),1,any)

grd_sf1 <- grd_sf4[grd_sf1,]

colores <- c("#2A83BF", "#A2D7AB", "#FDF283", "#FDC173", "#EA5948", "#BC141A")


p4 <- ggplot() +
  geom_tile(data = grd_sf1, aes(x = st_coordinates(grd_sf1)[,1], 
                                y = st_coordinates(grd_sf1)[,2], 
                                fill = predicted_HA)) +
  geom_sf(data = municipios, fill = NA, color = "black") +  # Mapa base de la regiC3n
  scale_fill_gradientn(colors = colores) +  # Etiquetas personalizadas
  labs(fill ="Ha Deforestadas") +
  theme_minimal() +
  coord_sf()+ggspatial::annotation_scale(
    location = "tl",
    bar_cols = c("grey60", "white")
  ) +
  ggspatial::annotation_north_arrow(
    location = "bl", which_north = "true",
    pad_x = unit(0, "in"), pad_y = unit(0, "in"),
    style = ggspatial::north_arrow_nautical(
      fill = c("grey40", "white"),
      line_col = "grey20"
    )
  )+
  xlab("Longitud")+
  ylab("Latitud")

#p4

#ggsave("MapaCurvasNivel4.pdf", p4, dpi=320)




############################################
############### GAM 4 Y PCA ## (k=2)###############


#### Librerías ####
library(mgcv)
library(tidyverse)
library(sf)
library(ggspatial)
library(viridis)

#### 1) Cargar datos y partición ####
load("Nurgie.RData")
train_data4 <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data4  <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)

#### 2) Variables paramétricas para PCA (sin Longitud/Latitud) ####
pca_vars <- c(
  "Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad",
  "Porcentaje_AguasR_Tratadas","Vida_Util_Disposicion_RS","Tasa_Homicidios",
  "Tasa_Extorsiones","Indice_Pobreza","Indice_Salud",
  "Indice_Pobreza_Multidimensional","IRCA","Cobertura_Educacion_Superior",
  "Indice_Gobernanza","Indice_Fortaleza_Institucional",
  "Actualizacion_Catastro_Rural","Tipo_Disposicion_Final_RS",
  "Recaudo_Impuesto_Predial","Participacion_Recursos_Publicos",
  "Indice_Productividad_Economica","Indice_Complementariedad_Economica",
  "Valor_Agregado_sin_Extractivas"
)

#### 3) Calcular PCA en entrenamiento con 2 componentes ####
pca_mod2 <- prcomp(
  train_data4[, pca_vars],
  center  = TRUE,
  scale.  = TRUE
)

#### 4) Extraer PC1–PC2 y conservar coords y respuesta ####
train_pcs2 <- as_tibble(pca_mod2$x[, 1:2]) %>%
  setNames(c("PC1","PC2")) %>%
  bind_cols(
    train_data4 %>% select(Longitud, Latitud, Ha_Bosque_Deforestado)
  ) %>%
  mutate(logY = log1p(Ha_Bosque_Deforestado))

#### 5) Ajustar GAM con spline espacial + PC1 y PC2 ####
modelo4_pca2 <- gam(
  logY ~
    s(Longitud, Latitud, k = 120) +
    PC1 + PC2,
  data = train_pcs2
)

# Diagnóstico del GAM
summary(modelo4_pca2)
gam.check(modelo4_pca2)

#### 6) Proyectar PCA en test y predecir ####
# Escalar test con los mismos parámetros de entrenamiento
scaled_test2 <- scale(
  test_data4[, pca_vars],
  center = pca_mod2$center,
  scale  = pca_mod2$scale
)

test_scores2 <- predict(pca_mod2, newdata = scaled_test2)
test_pcs2    <- as_tibble(test_scores2[, 1:2]) %>%
  setNames(c("PC1","PC2")) %>%
  bind_cols(
    test_data4 %>% select(Longitud, Latitud, Ha_Bosque_Deforestado)
  ) %>%
  mutate(
    pred_log2 = predict(modelo4_pca2, newdata = .),
    pred_gam2 = expm1(pred_log2)
  )

#### 7) Gráfico Real vs. Predicho ####
plot(
  test_pcs2$Ha_Bosque_Deforestado, test_pcs2$pred_gam2,
  main = "Real vs Predicho (Test) — PCA k = 2",
  xlab = "Ha Bosque Deforestado (real)",
  ylab = "Predicción GAM (ha)"
)

#### 8) Cálculo de métricas ####
y_true2     <- test_pcs2$Ha_Bosque_Deforestado
y_pred2     <- test_pcs2$pred_gam2
y_true_adj2 <- ifelse(y_true2 == 0, 1, y_true2)

mse2  <- mean((y_true2 - y_pred2)^2)
rmse2 <- sqrt(mse2)
mae2  <- mean(abs(y_true2 - y_pred2))
mape2 <- mean(abs((y_true2 - y_pred2) / y_true_adj2)) * 100
r2_2  <- cor(y_true2, y_pred2)^2

cat("MSE:  ", round(mse2, 4), "\n")
cat("RMSE: ", round(rmse2, 4), "\n")
cat("MAE:  ", round(mae2, 4), "\n")
cat("MAPE:", round(mape2, 1), "%\n")
cat("R2:   ", round(r2_2, 4), "\n")







############################################
############### GAM 4 Y PCA (k=5)###############


#### Librerías ####
library(mgcv)
library(tidyverse)
library(sf)
library(ggspatial)
library(viridis)

#### 1) Cargar datos y partición ####
load("Nurgie.RData")
train_data4 <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data4  <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)

#### 2) Variables paramétricas para PCA (sin Longitud/Latitud) ####
pca_vars <- c(
  "Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad",
  "Porcentaje_AguasR_Tratadas","Vida_Util_Disposicion_RS","Tasa_Homicidios",
  "Tasa_Extorsiones","Indice_Pobreza","Indice_Salud",
  "Indice_Pobreza_Multidimensional","IRCA","Cobertura_Educacion_Superior",
  "Indice_Gobernanza","Indice_Fortaleza_Institucional",
  "Actualizacion_Catastro_Rural","Tipo_Disposicion_Final_RS",
  "Recaudo_Impuesto_Predial","Participacion_Recursos_Publicos",
  "Indice_Productividad_Economica","Indice_Complementariedad_Economica",
  "Valor_Agregado_sin_Extractivas"
)

#### 3) Calcular PCA en entrenamiento ####
pca_mod5 <- prcomp(
  train_data4[, pca_vars],
  center  = TRUE, 
  scale.  = TRUE
)

#### 4) Extraer PC1–PC5 y conservar coords y respuesta ####
train_pcs5 <- as_tibble(pca_mod5$x[, 1:5]) %>% 
  setNames(paste0("PC", 1:5)) %>%
  bind_cols(
    train_data4 %>% select(Longitud, Latitud, Ha_Bosque_Deforestado)
  ) %>%
  mutate(logY = log1p(Ha_Bosque_Deforestado))

#### 5) Ajustar GAM: spline en Lat/Lon + PCs ####
modelo4_pca5 <- gam(
  logY ~ 
    s(Longitud, Latitud, k = 120) +
    PC1 + PC2 + PC3 + PC4 + PC5,
  data = train_pcs5
)

# Diagnóstico rápido
summary(modelo4_pca5)
gam.check(modelo4_pca5)

#### 6) Proyectar PCA en test y predecir ####
# Escalado de test con los mismos parámetros
scaled_test5 <- scale(
  test_data4[, pca_vars],
  center = pca_mod5$center,
  scale  = pca_mod5$scale
)
test_scores5 <- predict(pca_mod5, newdata = scaled_test5)

test_pcs5 <- as_tibble(test_scores5[, 1:5]) %>% 
  setNames(paste0("PC", 1:5)) %>%
  bind_cols(
    test_data4 %>% select(Longitud, Latitud, Ha_Bosque_Deforestado)
  ) %>%
  mutate(
    pred_log5 = predict(modelo4_pca5, newdata = .),
    pred_gam5 = expm1(pred_log5)
  )

#### 7) Gráfico Real vs. Predicho ####
plot(
  test_pcs5$Ha_Bosque_Deforestado, test_pcs5$pred_gam5,
  main = "Real vs Predicho (Test) — PCA k = 5",
  xlab = "Ha Bosque Deforestado (real)",
  ylab = "Predicción GAM (ha)"
)

#### 8) Métricas de desempeño ####
y_true5     <- test_pcs5$Ha_Bosque_Deforestado
y_pred5     <- test_pcs5$pred_gam5
y_true_adj5 <- ifelse(y_true5 == 0, 1, y_true5)

mse5  <- mean((y_true5 - y_pred5)^2)
rmse5 <- sqrt(mse5)
mae5  <- mean(abs(y_true5 - y_pred5))
mape5 <- mean(abs((y_true5 - y_pred5) / y_true_adj5)) * 100
r2_5  <- cor(y_true5, y_pred5)^2

cat("MSE:  ", round(mse5, 4), "\n")
cat("RMSE: ", round(rmse5, 4), "\n")
cat("MAE:  ", round(mae5, 4), "\n")
cat("MAPE:", round(mape5, 1), "%\n")
cat("R2:   ", round(r2_5, 4), "\n")


