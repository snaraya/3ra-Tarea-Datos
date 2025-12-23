
library(tidyverse)
library(zoo)
library(factoextra)
library(FactoMineR)
library(corrplot)


# Descargamos al ambiente la base de datos, seleccionamos las variables que nos son de interés, nos aseguramos que no existan NAs que puedan interferir con el análisis, y estandarizamos los valores de las variables:

## Base de datos -----

Spotify_Youtube <- read_csv("data/Spotify_Youtube.csv")

base_select <- Spotify_Youtube %>% select(Danceability,
                                          Energy,
                                          Key,
                                          Acousticness,
                                          Instrumentalness,
                                          Liveness,
                                          Valence,
                                          Tempo)

base_select <- base_select %>% drop_na()

glimpse(base_select)

base_numeric <- as.data.frame(base_select)


## Estandarización -----

base_std <- scale(base_numeric)

head(base_std)

base_std |> 
  as.data.frame() |> 
  writexl::write_xlsx("head_estandarizacion.xlsx")

# A partir de la base anterior, se aplica al Análisis de Componentes Principales, a través del comando princomp()

## PCA ----

base_pca <- princomp(base_std)

summary(base_pca)
  
# A partir de lo obtenido, se puede ver como solamente con 2 componentes, es posible explicar el 45% de la variabilidad observada en la base de datos, lo que nos permite construir instrumentos de visualización suficientemente explicativos para realizar un análisis exploratorio a partir de ellos. Empero, en pos de realizar un trabajo exploratorio lo más completo posible, se realizarán también biplots para los componentes 3 y 4, lo que nos permitirá observar hasta un 70% de la variabilidad de la base.
  
# Así, se procede a construir una serie de instrumentos de visualización de la estructura de los datos. Específicamente, se construye una matriz de correlación, un scree plot y biplots para los pares de componentes 1, 2 y 3, 4.


## Matriz de correlación -----

cor_matrix <- cor(base_std) 

corrplot(cor_matrix, 
         method = "color", 
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.7)


## Scree plot -----

fviz_eig(base_pca, addlabels = TRUE,
         barfill = "#990066",
         barcolor = "#990066",
         ncp = 10,
         xlab = "Dimensiones",
         ylab = "Porcentaje de la varianza explicada")


# En la imagen se puede observar más claramente como cada componente aporta a la variación de la base de datos, con el primer componente explicando un 30%, mientras que el segundo explica casi un 15%, y el 3er y 4to componente explican alrededor del 12% cada uno.


## Biplot para componentes 1 y 2 -----

fviz_pca_biplot(base_pca, 
                col.var = "#990066",
                col.ind = "grey60",
                alpha.ind = 0.1,
                label = "var",
                repel = T)


# Otra manera de visualizar la información de un biplot es a traves de la función fviz_pca_var, que nos permite observar más claramente la contribución de cada variable, y permite una visualización sin tanto "ruido" de fondo en el gráfico, lo cual hace más fácil su interpretación.


fviz_pca_var(base_pca,
             col.var = "contrib",
             gradient.cols = c("blue", "yellow", "red"),
             repel = TRUE,        
             title = "Mapa de variables - Spotify Features")


## Biplot para los componentes 3 y 4 -----

fviz_pca_biplot(base_pca, 
                axes = c(3,4),
                col.var = "#990066",
                col.ind = "grey60",
                alpha.ind = 0.1,
                label = "var",
                repel = T)
