# 3ra-Tarea-Datos

**Para la tarea anterior, se realizó un análisis con respecto a qué características propias de una canción hacen que esta sea exitosa comercialmente. Específicamente, se realizó una evaluación de correlación entre 10 características determinadas de las canciones y la cantidad de reproducciones y visualizaciones de las mismas en Spotify y Youtube.**

**Sin embargo, un análisis exploratorio más concreto podría haber sido necesario previo al análisis de correlación, con tal de comprender de mejor manera las características y estructura inherentes dentro de la propia base de datos. Para esto, se desarrollará un análisis exploratorio bajo un método de PCA, a partir de la misma base de datos que la tarea anterior.**

------------------------------------------------------------------------

Primeramente, se importan las librerías necesarias

```{r}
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

| Danceability | Energy | Key | Acousticness | Instrumentalness | Liveness | Valence | Tempo |
|:-------:|:-------:|:-------:|:-------:|:-------:|:-------:|:-------:|:-------:|
| 1,199369 | 0,325709 | 0,195628 | -0,98909 | -0,27751 | 2,489033 | 0,986579 | 0,605857 |
| 0,340181 | 0,31637 | 0,754842 | -0,71476 | -0,28601 | -0,87355 | 1,312523 | -0,94247 |
| 0,455143 | 1,343703 | -1,20241 | -0,86984 | -0,04689 | -0,45998 | 0,086158 | -0,4268 |
| 0,418839 | 0,484479 | -0,9228 | -1,01824 | 2,344167 | -0,76853 | 0,196164 | -0,00728 |
| 0,261523 | 0,274343 | 1,314056 | -0,92992 | -0,28956 | -0,73411 | -0,01977 | 1,599602 |
| 0,848433 | 1,194272 | 1,593663 | -0,9383 | 0,160085 | 0,61994 | 1,776993 | -0,01266 |
| 0,582206 | 1,222291 | -0,36359 | -0,97638 | 1,066109 | 0,780148 | -0,70018 | 0,216088 |
| 0,642712 | 0,839376 | 1,593663 | -0,99038 | 0,129557 | -0,48372 | -0,27645 | 0,659916 |
| 0,733471 | 1,297006 | -0,9228 | -1,00631 | 0,243392 | 0,780148 | 0,460994 | -0,02118 |

A partir de la base anterior, se aplica al Análisis de Componentes Principales, a través del comando `princomp()`

```{r}
base_pca <- princomp(base_std)

summary(base_pca)
```

|   | PC1 | PC2 | PC3 | PC4 | PC5 | PC6 | PC7 | PC8 |
|-----------|--------|--------|--------|--------|--------|--------|--------|--------|
| Desviación estándar | 1.5522913 | 1.0891426 | 1.0027540 | 0.9949414 | 0.9322726 | 0.8637300 | 0.71955397 | 0.52481435 |
| Proporción de la varianza explicada | 0.3012156 | 0.1482861 | 0.1256955 | 0.1237445 | 0.1086468 | 0.0932582 | 0.06472286 | 0.03443042 |
| Proporción de la varianza acumulada | 0.3012156 | 0.4495017 | 0.5751972 | 0.6989417 | 0.8075885 | 0.9008467 | 0.96556958 | 1.00000000 |

**A partir de lo obtenido, se puede ver como solamente con 2 componentes, es posible explicar el 45% de la variabilidad observada en la base de datos, lo que nos permite construir instrumentos de visualización suficientemente explicativos para realizar un análisis exploratorio a partir de ellos. Empero, en pos de realizar un trabajo exploratorio lo más completo posible, se realizarán también biplots para los componentes 3 y 4, lo que nos permitirá observar hasta un 70% de la variabilidad de la base.**

Así, se procede a construir una serie de instrumentos de visualización de la estructura de los datos. Específicamente, se construye una matriz de correlación, un scree plot y biplots para los pares de componentes 1, 2 y 3, 4.

#### Matriz de correlación

```{r}
cor_matrix <- cor(base_std) 
corrplot(cor_matrix, 
         method = "color", 
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.7)
```

<img src="https://github.com/user-attachments/assets/b137d9a3-442f-426a-ba00-d06f318c4947" alt="image" width="875" height="540"/>

#### Scree plot

```{r}
fviz_eig(base_pca, addlabels = TRUE,
         barfill = "#990066",
         barcolor = "#990066",
         ncp = 10,
         xlab = "Dimensiones",
         ylab = "Porcentaje de la varianza explicada")
```

<img src="https://github.com/user-attachments/assets/d86aa69e-d036-4420-b7c2-29071b16ccde" alt="image" width="875" height="540"/>

En la imagen se puede observar más claramente como cada componente aporta a la variación de la base de datos, con el primer componente explicando un 30%, mientras que el segundo explica casi un 15%, y el 3er y 4to componente explican alrededor del 12% cada uno.

#### Biplot para componentes 1 y 2

```{r}
fviz_pca_biplot(base_pca, 
                col.var = "#990066",
                col.ind = "grey60",
                alpha.ind = 0.1,
                label = "var",
                repel = T)
```

<img src="https://github.com/user-attachments/assets/bb5b2a84-e1b3-4a6c-8405-f3ed31729848" alt="image" width="875" height="540"/>

Otra manera de visualizar la información de un biplot es a traves de la función `fviz_pca_var`, que nos permite observar más claramente la contribución de cada variable, y permite una visualización sin tanto "ruido" de fondo en el gráfico, lo cual hace más fácil su interpretación.

```{r}
fviz_pca_var(base_pca,
             col.var = "contrib",
             gradient.cols = c("blue", "yellow", "red"),
             repel = TRUE,        
             title = "Mapa de variables - Spotify Features")
```

<img src="https://github.com/user-attachments/assets/6e9d05f3-e030-46cd-9a99-5140d024ba9f" alt="image" width="875" height="540"/>

#### Biplot para componentes 3 y 4

```{r}
fviz_pca_biplot(base_pca, 
                axes = c(3,4),
                col.var = "#990066",
                col.ind = "grey60",
                alpha.ind = 0.1,
                label = "var",
                repel = T)
```

<img src="https://github.com/user-attachments/assets/89ff3f63-d207-49fc-9ddc-93c2dc4e45a1" alt="image" width="875" height="540"/>

---O---

Estas visualizaciones nos permiten observar varias características interesantes con respecto a la base de datos con la que se trabajó en la tarea anterior. Por ejemplo, se puede percibir en primer lugar, una clara distinción entre **dos grandes grupos musicales**, que entre ellos explican un 45% aproximadamente de la variabilidad (como se mencionó previamente).

-   El **primer componente** (que explica un 30%), divide claramente las canciones en 2 grupos: un grupo de canciones que son más bailables, con mayor `Energy` y `Valence` (grupo hacia la derecha), y aquellas que son canciones más del tipo acústicas e instrumentales (grupo hacia la izquierda).

-   Con respecto al **segundo componente**, si bien es menos dominante en su participación en la variación de la base, sí muestra una caracterización de carga negativa por el `Tempo` y `Liveness` de las canciones.

Es necesario destacar, por supuesto, que esta caracterización de las canciones es limitada. Los clusters de características no están tan claramente definidos, y que los primeros 2 componentes expliquen solo un 45% indica que la estructura de los datos es más compleja que lo observado hasta el momento. Sin embargo, permite ilustrar ciertas tendencias y características iniciales que pueden actuar como base para análisis posteriores más profundos y desarrollados.

Por otro lado, se puede observar cómo ciertas variables presentan grados de correlación específica entre sí, tanto a partir de la matriz de correlación como de los ángulos entre las flechas del biplot. Así, se observa una **correlación positiva** entre `Danceability` y `Valence`, y entre `Liveness` y `Tempo`. Por otro lado, se observan **correlaciones negativas** entre la `Energy` y la `Acousticness` de una canción, y entre la `Danceability` y la `Instrumentalness` de una canción.

Finalmente, al extender el análisis hacia los componentes 3 y 4 se observa que estos capturan dimensiones musicales que **no estaban presentes en los primeros componentes**. En particular, el componente 3 contrapone la tonalidad [`Key`] con la variable `Liveness`, una relación que no había aparecido en PC1 y PC2. Por su parte, el componente 4 se estructura principalmente a partir de la oposición entre `Tempo` y `Liveness`. Esto ilustra la complejidad estructural de los datos presentes en la base.
