
library(ggplot2)
library(dplyr)
library(sf)
library(RColorBrewer)
library(cluster) 
library(patchwork)
library(factoextra)


load("Nurgie.RData")  

# Filtrado de datos de entrenamiento y prueba
train_data <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data  <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)

# Vector con variables de SARAR_1
vars <- c(
  "Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad","Porcentaje_AguasR_Tratadas",
  "Vida_Util_Disposicion_RS","Personas_Afectadas_Desastres","Personas_Fallecidas_Desastres",
  "Viviendas_Destruidas_Desastres","Viviendas_Averiadas_Desastres","Tasa_Homicidios","Tasa_Extorsiones",
  "Tasa_Secuestros","Tasa_Lesiones_Personales","Tasa_Hurtos","Indice_Pobreza","Indice_Salud","Indice_Educacion",
  "Indice_Pobreza_Multidimensional","IRCA","Cobertura_Educacion_Superior","Indice_Gobernanza",
  "Indice_Fortaleza_Institucional","Indice_Participacion_Ciudadana","Actualizacion_Catastro_Urbano",
  "Actualizacion_Catastro_Rural","Tipo_Disposicion_Final_RS","Pertenencia_Asociacion_Municipios",
  "Recaudo_Impuesto_Predial","Participacion_Recursos_Publicos","Indice_Productividad_Economica",
  "Indice_Competitividad","Indice_Complementariedad_Economica","Valor_Agregado_sin_Extractivas"
)


# Preparar matriz, escalar y PCA
X        <- train_data[, vars] %>% na.omit()
X_scaled <- scale(X)
pca      <- prcomp(X_scaled, center = TRUE, scale. = FALSE)
summary(pca)

plot(pca, type = "l")     # Scree plot

fviz_eig(
  pca, 
  ncp = 10,             
  addlabels = TRUE,     
  barfill   = "steelblue",
  linecolor = "firebrick") +
  labs(
    x        = "Componente Principal",
    y        = "Porcentaje de varianza explicado") +
  theme_minimal()




# Extraer scores de PC1 y PC2
scores <- as.data.frame(pca$x[,1:2])
colnames(scores) <- c("PC1","PC2")


# k-means clustering sobre PC1 & PC2 --- Evaluar silueta media para k = 2 ... 10
set.seed(123)
sil_widths <- sapply(2:10, function(k){
  km   <- kmeans(scores, centers = k, nstart = 25)
  sil  <- silhouette(km$cluster, dist(scores))
  mean(sil[, "sil_width"])})

results <- data.frame(
  k = 2:10,
  sil_width = sil_widths)
print(results)


# Seleccionar k óptimo
best_k <- results$k[which.max(results$sil_width)]
cat("k óptimo según silhouette media:", best_k, "\n")


# Gráfica Silhouette Vs n_clusters

ggplot(results, aes(x = k, y = sil_width)) +
  geom_line(color = "steelblue", size = 1) + 
  geom_point(size = 3, color = "steelblue") +
  geom_point(
    data = subset(results, k == best_k),
    aes(x = k, y = sil_width),
    color = "firebrick", size = 4) +
  geom_vline(
    xintercept = best_k,
    linetype   = "dashed",
    color      = "firebrick",
    size       = 0.8)+
  labs(
    title = "Silhouette media vs. número de clusters",
    x     = "Número de clusters (k)",
    y     = "Silhouette media"
  )+
  theme_minimal(base_size = 14) +
  theme(
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    axis.ticks       = element_line(color = "grey80"),
    plot.title       = element_text(face = "bold", hjust = 0.5))


# Re-ajustar k-means con k óptimo y plot de silueta
km_opt   <- kmeans(scores, centers = best_k, nstart = 25)
sil_opt  <- silhouette(km_opt$cluster, dist(scores))

# Asignar clusters al data.frame
train_data$cluster_km <- factor(km_opt$cluster)

# Ancho medio de silueta
avg_sil_width <- mean(sil_opt[, "sil_width"])
cat("Ancho medio de silueta:", round(avg_sil_width, 4), "\n")
print(summary(sil_opt))


# Visualizar clusters en espacio PC1 vs PC2

cluster_cols <- brewer.pal(n = best_k, name = "Set2")

df_scores <- bind_cols(scores, cluster = train_data$cluster_km)

#Calcular centroides
centroids_pc <- df_scores %>%
  group_by(cluster) %>%
  summarise(
    PC1 = mean(PC1),
    PC2 = mean(PC2),
    .groups = "drop"
  )

p_cluster <- ggplot(df_scores, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_point(data = centroids_pc <- df_scores %>%
               group_by(cluster) %>%
               summarise(
                 PC1 = mean(PC1),
                 PC2 = mean(PC2),
                 .groups = "drop"
               ),
             aes(x = PC1, y = PC2),
             inherit.aes = FALSE,
             shape = 4,            # “+” marcar centroide
             size = 1,
             stroke = 2,
             color = "firebrick") +
  scale_color_manual(values = cluster_cols, name = "Cluster") +
  labs(title = "Clustering (k-means) sobre PC1–PC2") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    legend.position = "right"
  )

p_cluster


# Silhouette plot
p_sil <- fviz_silhouette(sil_opt) +
  scale_fill_manual(values = cluster_cols) + 
  labs(title = "Silhouette PC1–PC2, k = 2
       ") +
  theme_minimal() +
  theme(
    legend.position = "none",
    plot.title = element_text(hjust = 0.5)
  )
  
p_sil


# Combinar gráficas
(p_sil | p_cluster) +
  plot_layout(widths = c(1, 1.2))


# Mapa final de clusters

municipios_clusters <- municipios %>%
  left_join(
    train_data %>% select(Codigo_DIVIPOLA, cluster_km),
    by = c("MPIO_CDPMP" = "Codigo_DIVIPOLA")
  )

ggplot(municipios_clusters) +
  geom_sf(aes(fill = cluster_km), color = NA) +
  geom_sf(fill = NA, color = "grey65", size = 0.01) +
  scale_fill_manual(values = cluster_cols, name = "Cluster") +
  labs(
    title    = paste0("Clusters de municipios (k = ", best_k, ")"),
    subtitle = "Basado en PC1–PC2 y silhouette"
  ) +
  theme_minimal()





#Centroide por cluster
#centroides <- train_data %>%
#  group_by(cluster_km) %>%
#  summarise(across(all_of(vars), ~ mean(.x, na.rm = TRUE)))
#print(centroides)








#########################################################
############## Silhouette y Davies-Bouldin ##############
#########################################################



#### librerías ####
library(ggplot2)
library(dplyr)
library(sf)
library(RColorBrewer)
library(cluster)       # silhouette()
library(clusterCrit)   # Davies–Bouldin
library(factoextra)    # fviz_eig, fviz_cluster, fviz_silhouette
library(patchwork)     # combinar plots




#getwd()             
#setwd("C:/Users/WINDOWS/Documents/MAD/PROFUNDIZACIÓN/DATOS_TESIS/MODELOS")
#### Datos y partición ####
load("Nurgie.RData")

train_data <- dataSar %>% filter(Anio >= 2010 & Anio <= 2018)
test_data  <- dataSar %>% filter(Anio >= 2019 & Anio <= 2022)

#### Variables para PCA / clustering ####
vars <- c(
  "Indice_Cuidado_Ambiental","Indice_Ecosistemas","Indice_Adaptabilidad",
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
  "Indice_Complementariedad_Economica","Valor_Agregado_sin_Extractivas"
)

#### PCA ####
X        <- train_data[, vars] %>% na.omit()
X_scaled <- scale(X)
pca      <- prcomp(X_scaled, center = TRUE, scale. = FALSE)

# Scree plot
plot_pca <- fviz_eig(pca, ncp = 10, addlabels = TRUE, barfill = "steelblue", linecolor = "red") +
  labs(
    x        = "Componente Principal",
    y        = "Porcentaje de varianza explicado"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title    = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "none"
  )

plot_pca

#ggsave("plot_pca.png", plot = plot_pca, width = 7, height = 5, dpi = 300)



#### Scores PC1 & PC2 ####
scores <- as.data.frame(pca$x[, 1:2])
colnames(scores) <- c("PC1", "PC2")


#### Evaluación de k (Silhouette y Davies–Bouldin) ####
ks <- 2:10
sil_widths <- numeric(length(ks))
db_index   <- numeric(length(ks))

for (i in seq_along(ks)) {
  k  <- ks[i]
  km <- kmeans(scores, centers = k, nstart = 25)
  sil_widths[i] <- mean(silhouette(km$cluster, dist(scores))[, "sil_width"])
  crit          <- intCriteria(as.matrix(scores), km$cluster, c("Davies_Bouldin"))
  db_index[i]   <- crit[["davies_bouldin"]]
}

results <- tibble(k = ks, sil_width = sil_widths, davies_b = db_index)


#### Graficar codo de Silueta y Davies-Bouldin ####
p_sil_vs_k <- ggplot(results, aes(k, sil_width)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "steelblue", size = 2) +
  geom_vline(xintercept = results$k[which.max(results$sil_width)],
             linetype = "dashed", color = "red") +
  geom_point(data = filter(results, sil_width == max(sil_width)),
             aes(k, sil_width),
             color = "red", size = 3) +
  labs(
    title = "a) Silhouette vs. número de clusters",
    x     = "k",
    y     = "Silueta media"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face   = "bold",
                              margin  = margin(b = 8)),  # margen inferior
    legend.position = "none"
  )

p_sil_vs_k

#ggsave("p_sil_vs_k.png", plot = p_sil_vs_k, width = 10, height = 8, dpi = 300)



p_db_vs_k <- ggplot(results, aes(k, davies_b)) +
  geom_line(color = "darkgreen", size = 1) +
  geom_point(color = "darkgreen", size = 2) +
  geom_vline(xintercept = results$k[which.min(results$davies_b)],
             linetype = "dashed", color = "red") +
  geom_point(data = filter(results, davies_b == min(results$davies_b)),
             aes(k, davies_b),
             color = "red", size = 3) +    # <-- ya tiene size=3
  labs(
    title = "b) Davies–Bouldin vs. número de clusters",
    x     = "k",
    y     = "Índice Davies–Bouldin"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face   = "bold",
                              margin  = margin(b = 8)),  # margen inferior
    legend.position = "none"
  )

p_db_vs_k

#ggsave("p_db_vs_k.png", plot = p_db_vs_k, width = 10, height = 8, dpi = 300)


# Mostrar lado a lado
codo_sil_db <- p_sil_vs_k + p_db_vs_k +
  plot_layout(ncol = 2, widths = c(1, 1)) &
  theme(
    plot.margin = margin(10, 10, 10, 10)  # deja un margen de 10 pts en cada lado
  )
codo_sil_db

##ggsave("codo_sil_db.png", plot = codo_sil_db, width = 12, height = 5, dpi = 300)



#### Clustering para k óptimos ####
best_k_sil <- results$k[which.max(results$sil_width)]
best_k_db  <- results$k[which.min(results$davies_b)]

set.seed(123)
km_sil <- kmeans(scores, centers = best_k_sil, nstart = 25)
km_db  <- kmeans(scores, centers = best_k_db,  nstart = 25)


#### Preparar data.frames con clusters y centroides ####

# Para silhouette
df_sil     <- scores
df_sil$cluster <- factor(km_sil$cluster)
centers_sil   <- as.data.frame(km_sil$centers)
colnames(centers_sil) <- c("PC1","PC2")

# Para Davies–Bouldin
df_db      <- scores
df_db$cluster  <- factor(km_db$cluster)
centers_db    <- as.data.frame(km_db$centers)
colnames(centers_db) <- c("PC1","PC2")



#### Graficar clusters mostrando centroides ####
cluster_sil <- ggplot(df_sil, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_point(data = centers_sil, aes(x = PC1, y = PC2),
             color = "black", shape = 4, size = 3) +
  scale_color_brewer(palette = "Set2") +
  labs(title = paste0("Clustering k=", best_k_sil, " (Silhouette)"),
       x = "PC1", y = "PC2") +
  theme_minimal()

cluster_db <- ggplot(df_db, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_point(data = centers_db, aes(x = PC1, y = PC2),
             color = "black", shape = 4, size = 3) +
  scale_color_brewer(palette = "Set2") +
  labs(title = paste0("Clustering k=", best_k_db, " (Davies–Bouldin)"),
       x = "PC1", y = "PC2") +
  theme_minimal()

# Mostrar lado a lado
cluster_sil + cluster_db



# Círculo de correlación de variables (PC1 y PC2)
corr1_2 <- fviz_pca_var(
  pca,
  axes           = c(1, 2),       # ejes a mostrar
  col.var        = "cos2",        # colorear por calidad de representación (cos2)
  gradient.cols  = c("dodgerblue2", "goldenrod1", "firebrick2"),
  repel          = TRUE           # para evitar solapamientos de etiquetas
) +
  theme_minimal(base_size = 14) 

corr1_2

#ggsave("corr1_2.png", plot = corr1_2, width = 10, height = 8, dpi = 300)





##### PRUEBA MAPAS #####

# Añadir el código DIVIPOLA a los data.frames de clusters

df_sil <- train_data %>%
  filter(!is.na(Ha_Bosque_Deforestado)) %>%      # mismo filtro que na.omit() en PCA
  select(Codigo_DIVIPOLA) %>%
  bind_cols( df_sil )

df_db  <- train_data %>%
  filter(!is.na(Ha_Bosque_Deforestado)) %>%
  select(Codigo_DIVIPOLA) %>%
  bind_cols( df_db )

# Unir clusters al sf de municipios
# El campo en municipios se llama MPIO_CDPMP, y equivale a Codigo_DIVIPOLA
muni_sil <- municipios %>%
  left_join(df_sil, by = c("MPIO_CDPMP" = "Codigo_DIVIPOLA"))

muni_db  <- municipios %>%
  left_join(df_db,  by = c("MPIO_CDPMP" = "Codigo_DIVIPOLA"))



# Dibujar mapas

cluster_cols <- RColorBrewer::brewer.pal(n = max(best_k_sil, best_k_db), name = "Set2")


library(ggspatial)

# Mapa Silhouette
map_sil <- ggplot(muni_sil) +
  geom_sf(aes(fill = cluster), color = NA) +
  geom_sf(fill = NA, color = "grey70", size = 0.1) +
  scale_fill_manual(
    values = cluster_cols[1:best_k_sil],
    name   = paste0("Cluster (k=", best_k_sil,")")
  ) +
  annotation_scale(
    location   = "tl",
    bar_cols   = c("grey60", "white"),
    style      = "bar"
  ) +
  annotation_north_arrow(
    location    = "tr",
    which_north = "true",
    style       = north_arrow_fancy_orienteering()
  ) +
  theme_minimal() +
  theme(
    plot.title            = element_text(hjust = 0.5, face = "bold"),
    legend.position       = c(0.05, 0.05),      
    legend.justification  = c(0, 0),            # (1,0) = esquina inferior derecha del área de trazado
    legend.background     = element_rect(fill="white", color="grey80"),  
    legend.key.size       = unit(0.8, "lines"),
    legend.title         = element_text(size = 7),  
    legend.text          = element_text(size = 6)   
  )

map_sil

ggsave("map_sil.png", plot = map_sil, width = 7, height = 5, dpi = 300)



# Mapa Davies–Bouldin
map_db <- ggplot(muni_db) +
  geom_sf(aes(fill = cluster), color = NA) +
  geom_sf(fill = NA, color = "grey70", size = 0.1) +
  scale_fill_manual(
    values = cluster_cols[1:best_k_db],
    name   = paste0("Cluster (k=", best_k_db,")")
  ) +
  annotation_scale(
    location   = "tl",
    bar_cols   = c("grey60", "white"),
    style      = "bar"
  ) +
  annotation_north_arrow(
    location    = "tr",
    which_north = "true",
    style       = north_arrow_fancy_orienteering()
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position       = c(0.05, 0.05),      
    legend.justification  = c(0, 0),            # (1,0) = esquina inferior derecha del área de trazado
    legend.background     = element_rect(fill="white", color="grey80"),  
    legend.key.size       = unit(0.8, "lines"),
    legend.title         = element_text(size = 7),  
    legend.text          = element_text(size = 6)
  )

map_db

ggsave("map_db.png", plot = map_db, width = 7, height = 5, dpi = 300)


