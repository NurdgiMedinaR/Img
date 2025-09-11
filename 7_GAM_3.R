
#### GAM 3 ####
###############

library(mgcv)
library(readr)
library(stargazer)
library(openxlsx)
library(spdep)
library(viridis)
library(tidyverse)

load("Nurgie.RData")

train_data3 <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data3 <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)


# Se eliminan variables con p > 0.10: 
#Personas_Afectadas_Desastres+ Personas_Fallecidas_Desastres+Viviendas_Destruidas_Desastres+
# Viviendas_Averiadas_DesastresTasa_Extorsiones+Tasa_Secuestros+Tasa_Lesiones_Personales+Tasa_Hurtos+
# Cobertura_Educacion_Superior+ Indice_Participacion_Ciudadana+Actualizacion_Catastro_Urbano+
# Pertenencia_Asociacion_Municipios+Indice_Competitividad+

modelo3 = gam(log(Ha_Bosque_Deforestado+1)~s(Longitud,Latitud, k=120)+Indice_Cuidado_Ambiental+
                Indice_Ecosistemas+Indice_Adaptabilidad+Porcentaje_AguasR_Tratadas+
                Vida_Util_Disposicion_RS+Tasa_Homicidios+Indice_Pobreza+
                Indice_Salud+Indice_Educacion+Indice_Pobreza_Multidimensional+IRCA+
                Indice_Gobernanza+Indice_Fortaleza_Institucional+Actualizacion_Catastro_Rural+
                Tipo_Disposicion_Final_RS+Recaudo_Impuesto_Predial+Participacion_Recursos_Publicos+
                Indice_Productividad_Economica+Indice_Complementariedad_Economica+
                Valor_Agregado_sin_Extractivas, data=train_data3)


plot(modelo3)
summary(modelo3)
#gam.check(modelo3)


# Predicciones

# Predicciones y métricas en TRAIN
train_data3 <- train_data3 %>%
  mutate(
    pred_log   = predict(modelo3, newdata = .),
    pred_gam   = expm1(pred_log),                  # retransformar
    y_true     = Ha_Bosque_Deforestado
  )

mse_train  <- mean((train_data3$y_true - train_data3$pred_gam)^2)
rmse_train <- sqrt(mse_train)
mae_train  <- mean(abs(train_data3$y_true - train_data3$pred_gam))
r2_train   <- cor(train_data3$y_true, train_data3$pred_gam)^2



# Predicciones y métricas en TEST
test_data3 <- test_data3 %>%
  mutate(
    pred_log = predict(modelo3, newdata = .),
    pred_gam = expm1(pred_log),
    y_true   = Ha_Bosque_Deforestado
  )

mse_test  <- mean((test_data3$y_true - test_data3$pred_gam)^2)
rmse_test <- sqrt(mse_test)
mae_test  <- mean(abs(test_dat3$y_true - test_data3$pred_gam))
r2_test   <- cor(test_data3$y_true, test_data3$pred_gam)^2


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


vis.gam(modelo3, view=c("Longitud","Latitud"),
        color = "terrain",
        type="response",ticktype = "detailed",theta=120,phi=30)

qq.gam(modelo3,rep=100,level=0.99,pch=19,cex=.2)
par(mfrow=c(2,2))
gam.check(modelo3)


df_sf3 <- st_as_sf(dataSar, coords = c("Longitud","Latitud"), crs = st_crs(municipios))


bbox3 <- st_bbox(df_sf3)  # Limites del dataframe original de puntos
grd3 <- expand.grid(Longitud= seq(bbox2["xmin"], bbox2["xmax"], by = 0.02),
                    Latitud = seq(bbox2["ymin"], bbox2["ymax"], by = 0.02))



# Convertir el grid a un objeto sf
grd_sf3 <- st_as_sf(grd3, coords = c("Longitud","Latitud"), crs = st_crs(municipios))


# Suponiendo que tienes un modelo GAM llamado "modelo_gam"

grd_sf3 <- grd_sf3 %>% 
  mutate(Indice_Cuidado_Ambiental=1,
         Indice_Ecosistemas=1,
         Indice_Adaptabilidad=1,
         Porcentaje_AguasR_Tratadas=1,
         Vida_Util_Disposicion_RS=1,
         Tasa_Homicidios=1,
         Indice_Pobreza=1,
         Indice_Educacion=1,
         Indice_Salud=1,
         Indice_Pobreza_Multidimensional=1,
         IRCA=1,
         Indice_Gobernanza=1,
         Indice_Fortaleza_Institucional=1,
         Actualizacion_Catastro_Rural=1,
         Tipo_Disposicion_Final_RS=1,
         Recaudo_Impuesto_Predial=1,
         Participacion_Recursos_Publicos=1,
         Indice_Productividad_Economica=1,
         Indice_Complementariedad_Economica=1,
         Valor_Agregado_sin_Extractivas=1,
         Longitud=st_coordinates(grd_sf)[,1],
         Latitud=st_coordinates(grd_sf)[,2])


### Muy demorado
## Tomate un cafC)
grd_sf3$predicted_HA <- predict(modelo3, newdata = grd_sf, type = "response")


grd_sf1 <- apply(st_intersects(grd_sf3, municipios),1,any)

grd_sf1 <- grd_sf3[grd_sf1,]

colores <- c("#2A83BF", "#A2D7AB", "#FDF283", "#FDC173", "#EA5948", "#BC141A")


p3 <- ggplot() +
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

#p3

ggsave("MapaCurvasNivel3.pdf", p3, dpi=320)
