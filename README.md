# 3ra-Tarea-Datos

#### Para la tarea anterior, se realizó un análisis con respecto a qué características propias de una canción hacen que esta sea exitosa comercialmente. Específicamente, se realizó una evaluación de correlación entre 10 características determinadas de las canciones y la cantidad de reproducciones y visualizaciones de las mismas en Spotify y Youtube. 
#### Sin embargo, un análisis exploratorio más concreto podría haber sido necesario previo al análisis de correlación, con tal de comprender de mejor manera las características y estructura inherentes dentro de la propia base de datos. Para esto, se desarrollará un análisis exploratorio bajo un método de PCA, a partir de la misma base de datos que la tarea anterior.

Primeramente, se importan las librerías necesarias
```
library(tidyverse)
library(zoo)
library(factoextra)
library(FactoMineR)
library(corrplot)
```
Descargamos al ambiente la base de datos, seleccionamos las variables que nos son de interés, nos aseguramos que no existan NAs que puedan interferir con el análisis, y estandarizamos los valores de las variables:

```{r selección de variables, orden de la base y estandarización}
Spotify_Youtube <- read_csv("~/2da Tarea Datos/Spotify_Youtube.csv")

base_select <- Spotify_Youtube %>% select(Danceability, Energy, Key, Acousticness, Instrumentalness, Liveness, Valence, Tempo)

base_select <- base_select %>% drop_na()

glimpse(base_numeric)

base_numeric <- as.data.frame(base_select)

base_std <- scale(base_numeric)

head(base_std)
```
<img width="1105" height="168" alt="image" src="https://github.com/user-attachments/assets/699655f7-1452-47b3-baf1-6b7bebb1212f" />

A partir de la base anterior, se aplica al Análisis de Componentes Principales, a través del comando princomp()
```
base_pca <- princomp(base_std)

summary(base_pca)
```
<img width="1085" height="126" alt="image" src="https://github.com/user-attachments/assets/c2076e75-042a-4aaf-baf4-5aadebc6bd70" />


#### A partir de lo obtenido, se puede ver como solamente con 2 componentes, es posible explicar el 45% de la variabilidad observada en la base de datos, lo que nos permite construir instrumentos de visualización suficientemente explicativos para realizar un análisis exploratorio a partir de ellos. Empero, en pos de realizar un trabajo exploratorio lo más completo posible, se realizarán también biplots para los componentes 3 y 4, lo que nos permitirá observar hasta un 70% de la variabilidad de la base.


Así, se procede a construir una serie de instrumentos de visualización de la estructura de los datos. Específicamente, se construye una matriz de correlación, un scree plot y biplots para los pares de componentes 1, 2 y 3, 4.
```
Matriz de correlación

cor_matrix <- cor(base_std) 
corrplot(cor_matrix, 
         method = "color", 
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.7)
```
<img width="875" height="540" alt="image" src="https://github.com/user-attachments/assets/b137d9a3-442f-426a-ba00-d06f318c4947" />


```
Scree plot
fviz_eig(base_pca, addlabels = TRUE,
         barfill = "#990066",
         barcolor = "#990066",
         ncp = 10,
         xlab = "Dimensiones",
         ylab = "Porcentaje de la varianza explicada")
```
<img width="875" height="540" alt="image" src="https://github.com/user-attachments/assets/d86aa69e-d036-4420-b7c2-29071b16ccde" />

En la imagen se puede observar más claramente como cada componente aporta a la variación de la base de datos, con el primer componente explicando un 30%, mientras que el segundo explica casi un 15%, y el 3er y 4to componente explican alrededor del 12% cada uno.
```
Biplot para componentes 1 y 2
fviz_pca_biplot(base_pca, 
                col.var = "#990066",
                col.ind = "grey60",
                alpha.ind = 0.1,
                label = "var",
                repel = T)
```
<img width="875" height="540" alt="image" src="https://github.com/user-attachments/assets/bb5b2a84-e1b3-4a6c-8405-f3ed31729848" />


Otra manera de visualizar la información de un biplot es a traves de la función fviz_pca_var, que nos permite observar más claramente la contribución de cada variable, y permite una visualización sin tanto "ruido" de fondo en el gráfico, lo cual hace más fácil su interpretación.


```
fviz_pca_var(base_pca,
             col.var = "contrib",
             gradient.cols = c("blue", "yellow", "red"),
             repel = TRUE,        
             title = "Mapa de variables - Spotify Features")
```

<img width="875" height="540" alt="image" src="https://github.com/user-attachments/assets/6e9d05f3-e030-46cd-9a99-5140d024ba9f" />

```
Biplot para los componentes 3 y 4
fviz_pca_biplot(base_pca, 
                axes = c(3,4),
                col.var = "#990066",
                col.ind = "grey60",
                alpha.ind = 0.1,
                label = "var",
                repel = T)
```
<img width="875" height="540" alt="image" src="https://github.com/user-attachments/assets/89ff3f63-d207-49fc-9ddc-93c2dc4e45a1" />

---O---

Estas visualizaciones nos permiten observar varias características interesantes con respecto a la base de datos con la que se trabajó en la tarea anterior.
Por ejemplo, se puede percibir en primer lugar, una clara distinción entre dos grandes grupos musicales, que entre ellos explican un 45% aproximadamente de la variabilidad (como se mencionó previamente). De estos 2 principales componentes, el primero (que explica un 30%), divide claramente las canciones en 2 grupos: un grupo de canciones que son más bailables, con mayor energía y positividad [valence] (grupo hacia la derecha), y aquellas que son canciones más del tipo acústicas e instrumentales (grupo hacia la izquierda).

Con respecto al segundo componente, si bien es menos dominante en su participación en la variación de la base, sí muestra una caracterización de carga negativa por el tempo y la reproducción en vivo (liveness) de las canciones.

Es necesario destacar, por supuesto, que esta caracterización de las canciones es limitada. Los clusters de características no están tan claramente definidos, y que los primeros 2 componentes expliquen solo un 45% igualmente indica que la estructura de los datos es más compleja que lo observado hasta el momento. Sin embargo, permite ilustrar ciertas tendencias y características iniciales que pueden actuar como base para análisis posteriores más profundos y desarrollados.

Por otro lado, se puede observar cómo ciertas variables presentan grados de correlación específica entre sí, tanto a partir de la matriz de correlación como de los ángulos entre las flechas del biplot. Así, se observa una correlación positiva entre bailabilidad y positividad y entre liveness y tempo. Por otro lado, se observan correlaciones negativas entre la energía y la "acousticness" de una canción, y entre la bailabilidad y la "instrumentalidad" de una canción.

Finalmente, Al extender el análisis hacia los componentes 3 y 4 se observa que estos capturan dimensiones musicales que no estaban presentes en los primeros componentes. En particular, el componente 3 contrapone la tonalidad (Key) con la variable Liveness, una relación que no había aparecido en Dim1 y Dim2. Por su parte, el componente 4 se estructura principalmente a partir de la oposición entre Tempo y Liveness. Esto ilustra la complejidad estructural de los datos presentes en la base.
