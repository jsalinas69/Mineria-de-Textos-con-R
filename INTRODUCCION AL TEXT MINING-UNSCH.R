#--------------------------------------#
#  INTRODUCCIÓN A LA MINERÍA DE TEXTOS #
#       Mg. Jesús Salinas Flores       # 
#       jsalinas@lamolina.edu.pe       #
#--------------------------------------#

rm(list = ls())
graphics.off()
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
getwd()
cat("\014")
options(scipen = 999)  # Eliminar la notación científica
options(digits = 8)    # Cantidad de dígitos significativos

# Paquetes  
library(pacman)
p_load(tidyverse, tidytext, tm, wordcloud, wordcloud2, 
       ggwordcloud, pdftools, patchwork, widyr, dplyr, 
       ggpage, ggrepel, ggimage)


#---------------------------#
#### I. Lectura de Datos ####
#---------------------------#

# Leer el documento Latin-1 y convertirlo a formato ASCII
# Mensaje a la Nación del presidente Martín Vizcarra
# 16 de setiembre del 2018. Cuestión de confianza
discurso1 <- scan("Discurso Presidencial Vizcarra_1.txt",
                  encoding = "latin1", what = "char", 
                  skip = 0, sep = "\n")  # UTF-8 # ASCII #@~

discurso1

head(discurso1)

tail(discurso1)

class(discurso1)

# Visualizaciones de texto basadas en páginas o documentos con ggpage
library(ggpage)  
ggpage_quick(discurso1)

patron <- c("Perú", "país", "peruano", 
            "peruana", "peruanos", "peruanas")

discurso1 %>%  
  ggpage_build() %>% 
  mutate(long_word = stringr::str_detect(word, paste(patron, collapse = "|"))) %>%
  ggpage_plot() + aes(fill = long_word) +
  labs(title = "Menciones al país en discurso de Vizcarra") +
  scale_fill_manual(values = c("grey70", "blue"),
                    labels = c("No menciona al país", "Si menciona al país"),
                    name = "Menciones a país")


#----------------------------------------------#
#### II. Construcción y Limpieza del Corpus ####
#----------------------------------------------#

# Convertir el texto en una tabla frecuencias de palabras
# Paso 1. Convertir las líneas de texto en una tabla, 
# Paso 2. Desarmar el texto en tokens (palabras) 
library(tidytext)
library(tm)
discurso1 <- tibble(discurso1) %>% 
             unnest_tokens(Token, discurso1) %>% 
             mutate(Token = removeNumbers(Token)) # Del paquete tm
             # filter( Token != "")

# discurso1 <- discurso1 %>% filter(!row_number() %in% c(1:50))
# discurso1 <- discurso1[-c(1:50), ]

discurso1

# Paso 3: Eliminar las palabras de función o palabras 
#         gramaticales. 
#         También se pueden agregar otras palabras que no se 
#         desean que sean consideradas en el análisis. 
#         A estas palabras que se quieren saltar se las suele 
#         llamar "stopwords" o palabras "vacías". 

# Eliminar stopwords
library(tm)
stopwords("spanish")

library(stopwords)
stopwords_getsources()

stopwords_es_1 <- tibble(Token = tm::stopwords(kind = "es"), Fuente="tm")
stopwords_es_2 <- tibble(Token = stopwords::stopwords(language = "es", source = "stopwords-iso")
                         , Fuente = "stopwords-iso")
stopwords_es_3 <- tibble(Token = stopwords::stopwords(language = "es", source = "snowball")
                         , Fuente = "snowball")
stopwords_es_4 <- tibble(Token = stopwords::stopwords(language = "es", source = "snowball")
                         , Fuente = "nltk")
stopwords_es_5 <- tibble(Token = c(""), Fuente = "Mis StopWords")

stopwords_es   <- rbind(stopwords_es_1, stopwords_es_2, stopwords_es_3, 
                        stopwords_es_4, stopwords_es_5)

stopwords_es   <- stopwords_es[!duplicated(stopwords_es$Token), ]


# Removiendo los stopwords
discurso1 <- discurso1 %>% 
             anti_join(stopwords_es, by = c("Token" = "Token") )

discurso1

# Limpieza del documento
discurso1       <- discurso1 %>% filter(Token != "república")
discurso1$Token <- str_replace(discurso1$Token, "perú", "país")
discurso1$Token <- str_replace(discurso1$Token, "peruanas", "peruanos")
discurso1$Token <- str_replace(discurso1$Token, "reformas", "reforma")


#------------------------------#
#### III. Gráfico de Barras ####
#------------------------------#

# Paso 4: Contar cuántas veces aparece cada palabra.
# Obteniendo frecuencias por palabra
discurso1_frecuencias <- discurso1 %>%
                         dplyr::count(Token, sort = TRUE)

discurso1_frecuencias

# Gráfico de barras con las 10 palabras más frecuentes:
grafico1 <- discurso1_frecuencias %>% 
            top_n(10) %>% 
            ggplot() + aes(x = fct_reorder(Token, n), 
                           y = n, fill = Token) +
            geom_col() +
            labs(x = NULL, y = "Frecuencia", 
                 title = "Mensaje Presidencial setiembre-2018") +
            theme_minimal() +
            theme(legend.position = "none")  +
            coord_flip() 
grafico1


#----------------------------------------#
#### IV. WordCloud - Nube de Palabras ####
#----------------------------------------#

# Nube de palabras con el paquete wordcloud
head(discurso1_frecuencias)

library(wordcloud)
windows()
set.seed(123)
wordcloud(words = discurso1_frecuencias$Token,
          freq  = discurso1_frecuencias$n,
          min.freq = 1,
          max.words = 200)

set.seed(123)
wordcloud(words = discurso1_frecuencias$Token,
          freq = discurso1_frecuencias$n,
          max.words = 500,
          random.order = FALSE,
          min.freq = 1,
          colors = brewer.pal(8, "Accent"))


set.seed(123)
wordcloud(words = discurso1_frecuencias$Token,
          freq  = discurso1_frecuencias$n,
          max.words = 100,
          random.order = FALSE,
          min.freq = 2,
          colors = brewer.pal(8, "Dark2"),
          scale = c(5, 0.1),
          rot.per = 0.3)

# Nube de palabras con el paquete wordcloud2
library(wordcloud2)
set.seed(2026)
wordcloud2(discurso1_frecuencias,
           size = 0.4,
           shape = 'star')


set.seed(2026)
wordcloud2(discurso1_frecuencias, 
           size = 0.4,
           shape = 'pentagon')

set.seed(2026)
wordcloud2(discurso1_frecuencias, 
           size = 0.4,
           shape = 'circle')

# Nube de palabras con el paquete ggwordcloud
library(ggwordcloud)
discurso1_frecuencias %>% filter(n >= 3) %>%
  ggplot() +
  aes(label = Token, size = n, 
      color = n, alpha = n) +
  geom_text_wordcloud(shape = "circle") +
  # definir rango de tamaño de palabras
  scale_size_continuous(range = c(3, 15)) +
  # definir el rango de la transparencia de palabras
  scale_alpha_continuous(range = c(0.4, 1)) +
  # definir la gradiente de color
  scale_color_gradient(low = "steelblue", high = "black")


#-----------------------------------#
#### V. Análisis de Sentimientos ####
#-----------------------------------#

# 1. Diccionario de sentimientos en inglés
get_sentiments("nrc")

# Otros diccionarios: bing”, “afinn”, “loughran”, “nrc” 
get_sentiments("bing")

get_sentiments("afinn")

get_sentiments("loughran")

# Diccionario de sentimientos nrc en inglés
get_sentiments("nrc") %>% 
  dplyr::count(sentiment) %>% 
  arrange(desc(n))

# 2. Lectura de diccionario NRC en castellano 
sentimientos <- read.delim("sentimientos.txt")

sentimientos <- as_tibble(sentimientos)

# Existen en el diccionario palabras con sentimientos 
# duplicados. Ejemplo: abandonado

sentimientos <- distinct(sentimientos)
# sentimientos <- sentimientos[!duplicated(sentimientos), ]

# View(sentimientos)

table(sentimientos$sentimiento)


# 3. Uniendo discurso con el diccionario de sentimientos 
discurso_sentimiento1 <- discurso1 %>% 
  inner_join(sentimientos, by = c("Token" = "palabra"))

# 4. Contando y graficando los sentimientos en el discurso 
discurso_sentimiento1 %>% 
  dplyr::count(sentimiento) %>% 
  ggplot() + aes(x = fct_reorder(sentimiento, n),
                 y = n,
                 fill = sentimiento) + 
  geom_col(show.legend = F) + coord_flip() +
  labs(title ="Análisis de sentimientos del discurso presidencial",
       subtitle = "16 de setiembre 2018-Martín Vizcarra",
       caption = "Fuente: Presidencia de la República del Perú",
       x = "Sentimientos",
       y = "Frecuencia") +
  theme_bw()

# 5. Visualizando las tres palabras más usadas por sentimiento 
contar_palabras1 <- discurso1 %>% 
  inner_join(sentimientos,
             by = c("Token" = "palabra")) %>%
  #filter(sentimiento %in% c("positivo","negativo")) %>%
  dplyr::count(Token, sentimiento) %>% 
  group_by(sentimiento) %>% 
  top_n(3, n) 

contar_palabras1

# 6. Creando un gráfico de barras de palabras por sentimiento 
ggplot(contar_palabras1) + 
  aes(x = fct_reorder(Token, n),
      y = n,
      fill = sentimiento) +
  geom_col(show.legend = FALSE) +
  facet_wrap( ~ sentimiento, scales = "free", ncol = 3) +
  labs(title = "Gráfico de palabras por sentimiento",
       subtitle = "Discurso de Martín Vizcarra (16 de setiembre 2018)",
       x = "Palabras", y = "Frecuencia") + 
  theme_bw() +
  coord_flip() 



#-------------------------------------------#
#### VI. Red de Coocurrencia de Palabras ####
#-------------------------------------------#

library(tidyverse)
library(widyr)   # permite calcular relaciones entre palabras que aparecen en un mismo grupo.
library(igraph)  # construye y manipula redes de conexiones.
library(ggraph)  # permite representar gráficamente esas redes

# 1. Seleccionar las 20 palabras más frecuentes
top20 <- discurso1 %>%
         count(Token, sort = TRUE) %>%
         slice_max(n, n = 20, with_ties = FALSE) %>%
         pull(Token)  # Extrae una sola columna
top20

# 2. Calcular coocurrencias
cooc <- discurso1 %>%
  mutate(ventana = (row_number() - 1) %/% 10) %>%
  pairwise_count(Token, ventana, sort = TRUE, upper = FALSE) %>%
  filter(item1 %in% top20 & item2 %in% top20 & n >= 2) %>%  # n>=2 ventanas
  slice_max(n, n = 30, with_ties = FALSE)  # n = 30 conexiones

# 3. Graficar la red
cooc %>%
  graph_from_data_frame(directed = FALSE) %>%
  ggraph(layout = "fr") +
  geom_edge_link(aes(width = n), alpha = 0.4, colour = "grey50") +
  geom_node_point(size = 5, colour = "steelblue") +
  geom_node_text(aes(label = name), repel = TRUE, size = 4) +
  scale_edge_width(limits = c(2, 6),
                   breaks = seq(2, 6),
                   guide = guide_legend(ncol = 2)) +
  labs(title = "Red de coocurrencia de palabras",
       subtitle = "Discurso presidencial de setiembre de 2018",
       edge_width = "Coocurrencias") +
  theme_void()


#-----------------------------------------------#
#### VII. Lectura y Análisis de Texto en PDF ####
#-----------------------------------------------#

library(pdftools)
discurso2 <- pdf_text("Mensaje_a_la_Nación_12-12-18.pdf")

# Ver páginas del corpus
discurso2[1:2]

discurso2 <- paste(discurso2, collapse = " ")

discurso2

# Buscando el encabezado de página
library(stringr)
str_count(discurso2, "MENSAJE A LA NACIÓN")
str_count(discurso2, "PRESIDENTE DE LA REPÚBLICA")
str_count(discurso2, "MARTÍN VIZCARRA CORNEJO")

discurso2 <-  str_remove_all(discurso2, "MENSAJE A LA NACIÓN")
discurso2 <-  str_remove_all(discurso2, "PRESIDENTE DE LA REPÚBLICA")
discurso2 <-  str_remove_all(discurso2, "MARTÍN VIZCARRA CORNEJO")

discurso2

# Buscando los números de página
str_count(discurso2, "\n[:blank:]+[:digit:]+\n")

# discurso2 <- str_replace_all(discurso2, "[:blank:]{2,}", " ")

# Buscando los signos de puntuación
#str_count(discurso2, "[:punct:]")

#discurso2 <- str_remove_all(discurso2, "[:punct:]")

# Buscando los números
str_count(discurso2, "[:digit:]")

discurso2 <- str_remove_all(discurso2, "[:digit:]")

discurso2

# Guardando como un archivo de texto plano
write_lines(discurso2, "Discurso Presidencial Vizcarra_2.txt")

# Replicando la secuencia realizada con el discurso 1
discurso2 <- scan("Discurso Presidencial Vizcarra_2.txt",
                  encoding = "UTF-8", what = "char", 
                  skip = 0, sep = "\n")

discurso2

head(discurso2)

tail(discurso2)

discurso2 <- tibble(discurso2) %>% 
             unnest_tokens(Token, discurso2) %>% 
             mutate(Token = removeNumbers(Token)) # Es innecesario

discurso2

# Removiendo los stopwords
discurso2 <- discurso2 %>% 
             anti_join(stopwords_es, by = c("Token" = "Token") )

discurso2

# Limpieza del corpus
discurso2$Token <- str_replace(discurso2$Token, "perú", "país")
discurso2$Token <- str_replace(discurso2$Token, "proyectos", "proyecto")
discurso2$Token <- str_replace(discurso2$Token, "ciudadana", "ciudadanía")

# Obteniendo frecuencias por palabra
discurso2_frecuencias <- discurso2 %>%
                         count(Token, sort = TRUE)

discurso2_frecuencias

# Gráfico de palabras más frecuentes
library(forcats)
grafico2 <- discurso2_frecuencias %>% 
            top_n(10) %>% 
            ggplot() + 
            aes(x = fct_reorder(Token, n), 
                y = n, fill = Token) + 
            geom_col() +
            labs(x = NULL, y = "Frecuencia", 
            title = "Mensaje Presidencial diciembre-2018" ) +
            theme_minimal() + 
            theme(legend.position = "none") +
            coord_flip()

grafico2

# Nube de palabras con el paquete wordcloud2
library(wordcloud2)

set.seed(2026)
wordcloud2(discurso2_frecuencias,
           size = 0.3,
           shape = 'circle')

# Análisis de Sentimientos 
discurso_sentimiento2 <- discurso2 %>% 
  inner_join(sentimientos, by = c("Token" = "palabra"))

#View(discurso_sentimiento2)

# Contando y graficando los sentimientos en el discurso 
discurso_sentimiento2 %>% 
  dplyr::count(sentimiento) %>% 
  ggplot() + aes(x = fct_reorder(sentimiento, n),
                 y = n,
                 fill = sentimiento) + 
  geom_col(show.legend = F) + coord_flip() +
  labs(title ="Análisis de sentimientos del discurso presidencial",
       subtitle = "Mensaje Presidencial de Martín Vizcarra (diciembre-2018)",
       caption = "Fuente: Presidencia de la República del Perú",
       x = "Sentimientos",
       y = "Frecuencia") +
  theme_bw()

# Visualizando las tres palabras más usadas por sentimiento
contar_palabras2 <- discurso2 %>% 
  inner_join(sentimientos,
             by = c("Token" = "palabra")) %>%
  #filter(sentimiento %in% c("positivo","negativo")) %>%
  dplyr::count(Token, sentimiento) %>% 
  group_by(sentimiento) %>% 
  top_n(3, n) 

contar_palabras2

ggplot(contar_palabras2) + 
  aes(x = fct_reorder(Token, n),
      y = n,
      fill = sentimiento) +
  geom_col(show.legend = FALSE) +
  facet_wrap( ~ sentimiento, scales = "free", ncol = 3) +
  labs(title= "Gráfico de palabras por sentimiento",
       subtitle = "Mensaje Presidencial de Martín Vizcarra (diciembre-2018)",
       x = "Palabras", y = "Frecuencia") + 
  theme_bw() +
  coord_flip() 

# Red de Coocurrencia de Palabras 
library(tidyverse)
library(widyr)   # permite calcular relaciones entre palabras que aparecen en un mismo grupo.
library(igraph)  # construye y manipula redes de conexiones.
library(ggraph)  # permite representar gráficamente esas redes

# 1. Seleccionar las 20 palabras más frecuentes
top20 <- discurso2 %>%
  count(Token, sort = TRUE) %>%
  slice_max(n, n = 20, with_ties = FALSE) %>%
  pull(Token)  # Extrae una sola columna

# 2. Calcular coocurrencias
cooc <- discurso2 %>%
  mutate(ventana = (row_number() - 1) %/% 10) %>%
  pairwise_count(Token, ventana, sort = TRUE, upper = FALSE) %>%
  filter(item1 %in% top20 & item2 %in% top20 & n >= 2) %>%  # n>=2 ventanas
  slice_max(n, n = 30, with_ties = FALSE)  # n = 30 conexiones

# 3. Graficar la red
cooc %>%
  graph_from_data_frame(directed = FALSE) %>%
  ggraph(layout = "fr") +
  geom_edge_link(aes(width = n), alpha = 0.4, colour = "grey50") +
  geom_node_point(size = 5, colour = "steelblue") +
  geom_node_text(aes(label = name), repel = TRUE, size = 4) +
  scale_edge_width(limits = c(2, 13),
                   breaks = seq(1,13,2),
                   guide = guide_legend(ncol = 2)) +
  labs(title = "Red de coocurrencia de palabras",
       subtitle = "Discurso presidencial de diciembre de 2018",
       edge_width = "Coocurrencias") +
  theme_void()


#-------------------------------------------------------#
#### VIII. Comparando ambos discursos presidenciales ####
#-------------------------------------------------------#

library(patchwork) 

# 1. Comparando los gráficos de barras
grafico1 + grafico2

# 2. Comparando la evolución del sentimiento
evolucion1 / evolucion2



#----------------------------------------------#
#### IX. Comparación visual de las palabras ####
#----------------------------------------------#

# Adicionando el campo discurso 
discurso1_frecuencias <-  discurso1_frecuencias %>% 
  mutate(discurso = "setiembre-2018")
discurso1_frecuencias %>% summarise(sum(n))

discurso2_frecuencias <-  discurso2_frecuencias %>% 
  mutate(discurso = "diciembre-2018")
discurso2_frecuencias %>% summarise(sum(n))

# Juntando ambos discursos 
discursos <- bind_rows(discurso1_frecuencias, 
                       discurso2_frecuencias)

#View(discursos)

comparacion_discursos <- discursos %>%
  pivot_wider(names_from = discurso, # spread()
              values_from = n,
              values_fill = list(n = 0))

comparacion_discursos   <- as.data.frame(comparacion_discursos)

# View(comparacion_discursos)

# View(comparacion_discursos %>% filter(`setiembre-2018` == `diciembre-2018`))

library(ggrepel)
comparacion_discursos %>% 
  mutate(frecuencia_ajustada = `diciembre-2018` * 576 / 1461) %>%
  filter(`setiembre-2018` + frecuencia_ajustada > 9) %>%
  ggplot() + aes(x = `setiembre-2018`, y = frecuencia_ajustada) +
  geom_abline(color = "gray50", size = 1.2, alpha = 0.8, lty = 2,
              slope = 1, intercept = 0) +
  geom_text_repel(aes(label = Token)) + 
  #xlim(0,20) + ylim(0,20)  +
  labs(title = "Comparación de las palabras en dos discursos",
       subtitle = "Frecuencias ajustadas a la longitud del discurso de setiembre de 2018",
       x = "Setiembre de 2018",
       y = "Diciembre de 2018 (frecuencia ajustada)") +
  scale_x_continuous(limits = c(0, 20), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 20), expand = c(0, 0)) +
  coord_fixed() -> gra_compara
gra_compara

# Supongamos que una palabra aparece 100 veces en diciembre:
# 100 * 576 / 1461 = 39.43
# Si el discurso de diciembre tuviera 576 palabras, manteniendo
# la misma proporción de uso, esperaríamos aproximadamente 39
# apariciones de esa palabra.
# Diciembre       Total
#   100            1461
#     x             576

library(ggimage)
gra_compara   + 
  geom_image(data = data.frame(x = 17.5, y = 5),
             aes(x = x, y = y),
             image = "Vizcarra1.jpg",
             size = 0.30,
             inherit.aes = FALSE) +
  geom_image(data = data.frame(x = 5, y = 15),
             aes(x = x, y = y),
             image = "Vizcarra2.jpg",
             size = 0.20,
             inherit.aes = FALSE) 


#--------------------------------------------#
#### X. Similitud textual entre discursos ####
#--------------------------------------------#

library(tidyverse)
library(widyr)

#View(discursos)

discursos %>% 
  pairwise_similarity(discurso, Token, n, upper = FALSE)


#-----------------------------------#
#### XI. Material Complementario ####
#-----------------------------------#

# Libro: Text Mining con R 
browseURL("https://www.tidytextmining.com/")

