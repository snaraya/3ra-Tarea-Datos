# 3ra-Tarea-Datos


```{r librerías}
library(tidyverse)
library(zoo)
library(factoextra)
library(FactoMineR)
library(corrplot)
```

## Para la tarea anterior, se realizó un análisis con respecto a qué características propias de una canción hacen que esta sea exitosa comercialmente. Específicamente, se realizó una evaluación de correlación entre 10 características determinadas de las canciones y la cantidad de reproducciones y visualizaciones de las mismas en Spotify y Youtube. Sin embargo, un análisis exploratorio más concreto podría haber sido necesario previo al análisis de correlación, con tal de comprender de mejor manera las relaciones inherentes dentro de la propia base de datos. Para esto, se desarrollará un análisis PCA exploratorio de la misma base de datos que la tarea anterior.

```{r selección de variables, orden de la base y estandarización}

Spotify_Youtube <- read_csv("~/2da Tarea Datos/Spotify_Youtube.csv")

#Acá seleccionamos las variables que nos son de interés, nos aseguramos que no existan NAs que puedan interferir con el análisis, y estandarizamos los valores de las variables


base_select <- Spotify_Youtube %>% select(Danceability, Energy, Key, Acousticness, Instrumentalness, Liveness, Valence, Tempo)

base_select <- base_select %>% drop_na()

glimpse(base_numeric)

base_numeric <- as.data.frame(base_select)

base_std <- scale(base_numeric)

head(base_std)
```


```{r PCA y selección}

base_pca <- princomp(base_std)

summary(base_pca)

#A partir de lo obtenido, se puede ver como solamente con 2 componentes, es posible explicar el 45% de la variabilidad observada en la base de datos, lo que nos permite construir instrumentos de visualización suficientemente explicativos para realizar un análisis exploratorio a partir de ellos.

base_pca$loadings[, 1:4]
```

```{r visualización}

# Se realiza una matriz de correlación con los datos estandarizados, similar a como se había construido en la tarea pasada, con tal de tener un mecanismo comparativo y poder realizar un trabajo más completo de exploración y comprensión de los datos

cor_matrix <- cor(base_std)
corrplot(cor_matrix, 
         method = "color", 
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.7)

#Se construyen un scree plot y un biplot, a partir de lo estudiado en clases y el material de apoyo entregado

fviz_eig(base_pca, addlabels = TRUE,
         barfill = "#990066",
         barcolor = "#990066",
         ncp = 10,
         xlab = "Dimensiones",
         ylab = "Porcentaje de la varianza explicada",
         )

fviz_pca_biplot(base_pca, 
                col.var = "#990066",
                col.ind = "grey60",
                alpha.ind = 0.1,
                label = "var",
                repel = T)

#Otra manera de visualizar la información de un biplot es a traves de la función _fviz_pca_var, que nos permite observar más claramente la contribución de cada variable, y permite una visualización sin tanto "ruido" de fondo en el gráfico, lo cual hace más fácil su interpretación.

fviz_pca_var(base_pca,
             col.var = "contrib",
             gradient.cols = c("blue", "yellow", "red"),
             repel = TRUE,        
             title = "Mapa de variables - Spotify Features")
```

# Estas visualizaciones nos permiten observar varias características interesantes con respecto a la base de datos con la que se trabajó en la tarea anterior.
# Por ejemplo, se puede percibir en primer lugar, una clara distinción entre dos grandes grupos musicales, que entre ellos explican un 45% aproximadamente de la variabilidad (como se mencionó previamente). De estos 2 principales componentes, el primero (que explica un 30%), divide claramente las canciones en 2 grupos: un grupo de canciones que son más bailables, con mayor energía y positividad [valence] (grupo hacia la derecha), y aquellas que son canciones más del tipo acústicas e instrumentales (grupo hacia la izquierda).
# Con respecto al segundo componente, si bien es menos dominante en su participación en la variación de la base, sí muestra una caracterización de carga negativa por el tempo y la reproducción en vivo (liveness) de las canciones.
# Es necesario destacar, por supuesto, que esta caracterización de las canciones es limitada. Los clusters de características no están tan claramente definidos, y que los primeros 2 componentes expliquen solo un 45% igualmente indica que la estructura de los datos es más compleja que lo observado hasta el momento. Sin embargo, permite ilustrar ciertas tendencias y características iniciales que pueden actuar como base para análisis posteriores más profundos y desarrollados.
# Por otro lado, se puede observar cómo ciertas variables presentan grados de correlación específica entre sí, tanto a partir de la matriz de correlación como de los ángulos entre las flechas del biplot. Así, se observa una correlación positiva entre bailabilidad y positividad y entre liveness y tempo. Por otro lado, se observan correlaciones negativas entre la energía y la "acousticness" de una canción, y entre la bailabilidad y la "instrumentalidad" de una canción.
