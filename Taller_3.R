################################# TALLER 3 ####################################

#Establecemos directrorio de trabajo.

setwd('/home/jey/Documents/Uniandes/Economía/2024-10/Taller Programación R/Talleres/Taller 3')

#Carga de paquetes necesarios para desarrollar el taller.

library(pacman)
p_load(rvest, #Web scrapping
       stringr, #Manipulación caracteres
       lubridate, #Manipulación fechas
       purrr, #Manipulación datos wescrapping
       dplyr, #Pipelines y otros
       quanteda, #
       vistime,
       tidyr,
       tibble,
       words2number, #Paso de datos numéricos escritos a números
       modelsummary,
       stargazer, #Estadísticas descriptivas
       tm,
       tokenizers,
       syuzhet,
       ggplot2,
       wordcloud,
       ggwordcloud,
       cowplot,
       png,
       magick,
       countries,
       sf
)

# Primer Punto ------------------------------------------------------------


###1.1. Consolidar a través de herramientas de web-scrapping una base de datos 
#que cuente con información de los precios de los libros, la calificación en 
#estrellas, la disponibilidad, una breve descripción de la obra, la categoría 
#del libro y cualquier otra variable que consideren relevante. Para esto, 
#utilicen la siguiente página web: All products | Books to Scrape - Sandbox.

#Definimos la URL de la primer página de libros (tiene una URL diferente)
url <- "https://books.toscrape.com/index.html"

#Extraemos los links definiendo el XPath del nodo que contiene los links
links <- url %>% read_html() %>%
  html_nodes(xpath = '//*[@id="default"]/div/div/div/div/section/div[2]/ol/li') %>%
  html_nodes("h3") %>%
  html_nodes("a") %>%
  html_attr("href")

#Hacemos el mismo proceso para las siguientes 49 páginas, iterando.
# Y pegamos las listas de todos los links de las páginas a la inicial.

urls <- paste0("https://books.toscrape.com/catalogue/page-",2:50,".html")

for (url in urls){
  links_pags <- read_html(url) %>%
    html_nodes(xpath = '//*[@id="default"]/div/div/div/div/section/div[2]/ol/li') %>%
    html_nodes("h3") %>%
    html_nodes("a") %>%
    html_attr("href")
  links = append(links,links_pags)
}

#Añadimos el prefijo de la página para poder navegar a cada link.
#Los links de la primera página tienen un /catalogue/ de más.
links_usables <- paste0('https://books.toscrape.com/', links[1:20])
links_usables_despues_20 <- paste0('https://books.toscrape.com/catalogue/', links[21:1000])
links_usables = append(links_usables,links_usables_despues_20)

#En un mismo Loop:
#Extraemos el nombre del libro
#Extraemos la calificación en estrellas
#Extraemos la descripción del libro
#Extraemos las variables contenidas en cada tabla de los links
#Lo anterior lo hacemos cada 100 libros, para no freir el servidor.

nombre <- list()
categoria <- list()
calificaciones <- list()
descripciones <- list()
tablas <- list()

for (link in links_usables[1:100]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2) #Añadimos un lag para ayudar a no freir el servidor
}

#Repetimos otras 9 veces este loop.

for (link in links_usables[101:160]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

#El link 161 no tiene descripción. Por ello, vamos a añadir "NA" en este campo.

name <- read_html(links_usables[161]) %>%
  html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
  html_text()
nombre <- append(nombre,name)
category <- read_html(links_usables[161]) %>%
  html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
  html_text()
categoria <- append(categoria,category)
rating <- read_html(links_usables[161]) %>%
  html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
  html_attr("class")
calificaciones <- append(calificaciones,rating)
descr <- 'NA'
descripciones <- append(descripciones,descr)
tabla_link <- read_html(links_usables[161]) %>% 
  html_table(fill = TRUE)
tablas <- append(tablas,tabla_link)

for (link in links_usables[162:200]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[201:300]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[301:400]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[401:500]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[501:600]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[601:700]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[701:800]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[801:900]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

for (link in links_usables[901:995]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

#El link 996 tampoco tiene descripción. Añadimos "NA" en este campo.

name <- read_html(links_usables[996]) %>%
  html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
  html_text()
nombre <- append(nombre,name)
category <- read_html(links_usables[996]) %>%
  html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
  html_text()
categoria <- append(categoria,category)
rating <- read_html(links_usables[996]) %>%
  html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
  html_attr("class")
calificaciones <- append(calificaciones,rating)
descr <- 'NA'
descripciones <- append(descripciones,descr)
tabla_link <- read_html(links_usables[996]) %>% 
  html_table(fill = TRUE)
tablas <- append(tablas,tabla_link)

for (link in links_usables[997:1000]){
  name <- read_html(link) %>%
    html_nodes(xpath = '//*[@id="content_inner"]/article/div[1]/div[2]/h1') %>%
    html_text()
  nombre <- append(nombre,name)
  category <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/ul/li[3]/a') %>%
    html_text()
  categoria <- append(categoria,category)
  rating <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/div[1]/div[2]/p[3]') %>%
    html_attr("class")
  calificaciones <- append(calificaciones,rating)
  descr <- read_html(link) %>%
    html_nodes(xpath = '/html/body/div/div/div[2]/div[2]/article/p') %>%
    html_text()
  descripciones <- append(descripciones,descr)
  tabla_link <- read_html(link) %>% 
    html_table(fill = TRUE)
  tablas <- append(tablas,tabla_link)
  Sys.sleep(2)
}

#Reducimos la lista "tablas" a un dataframe usando reduce() de la libreria purrr

df <- unlist(tablas)
df <- tablas %>% reduce(bind_rows)

#Creamos una columna para identificar cada libro y sus valores en formato long.
df$id <- rep(1:(nrow(df)/7), each = 7)

#Convertimos la tabla a formato wide.
df <- pivot_wider(df, 
                       id_cols = id,
                       names_from = X1,
                       values_from = X2)

#Añadimos las columnas de nombre, calificación y descripción al data frame.

nombre <- unlist(nombre)
categoria1 <- unlist(categoria)
calificaciones <- unlist(calificaciones)
descripciones1 <- unlist(descripciones)

df <- add_column(df, nombre, .after = 'id')
df <- add_column(df, categoria1, .after = 'nombre')
names(df)[names(df) == 'categoria1'] <- 'Categoria'
df$Calificacion <- calificaciones
df$Descripcion <- descripciones1


###Preprocesamiento. 

#Hay variables que parecen poseer un solo valor para todas las
#observaciones. Confirmamos esto:

unique(df$`Product Type`) #[1] "Books"
unique(df$Tax) #[1] "£0.00"
unique(df$`Number of reviews`) #[1] "0"

#Verificamos si las columnas de los precios con y sin impuestos son idénticas:

all(df$`Price (excl. tax)` == df$`Price (incl. tax)`) #[1] TRUE

#Convertimos los precios a valores numéricos

df$`Price (excl. tax)` <- as.numeric(gsub("£", "", df$`Price (excl. tax)`))
names(df)[names(df) == 'Price (excl. tax)'] <- 'Precio'

#Procedemos a eliminar las columnas redundantes o no informativas:

df <- subset(df, select = -c(`Product Type`, Tax, `Number of reviews`, 
                             `Price (incl. tax)`))

#Reducimos la variable Availability para que solo tenga valores numéricos

df$Availability <- as.numeric(gsub('\\D', '', df$Availability))
names(df)[names(df) == 'Availability'] <- 'Unidades Disponibles'

#Reducimos la variable Calificacion para que solo tenga el valor numérico del
#rating

df$Calificacion <- gsub('star-rating ', '', df$Calificacion)
df$Calificacion <- as.numeric(to_number(df$Calificacion))

#Exportamos el data frame final
df <- as.data.frame(df)
write.csv(df, 'base_datos_libros_final.csv', row.names = FALSE)



###1.2. Realizar un análisis exploratorio de la base de datos, presentando y 
#explicando las estadísticas descriptivas que consideren relevantes para 
#explicar los datos.

#Estadísticas descriptivas para variables numéricas.
estadisticas_descriptivas <- stargazer(df, type = "html",
                                       title = "Estadísticas descriptivas",
                                       out = "EstadisticasDescriptivas.html",
                                       digits = 2)

#Gráficos de barras para variables Categoría y Descripción (longitud)
cuenta_categorias <- table(df$Categoria)
barplot(cuenta_categorias, main = "Frecuencia de Categorías de Libros", 
        xlab = "Categoría", ylab = "Frecuencia", las = 2, cex.names = 0.8)

df$Descripcion_Length <- nchar(as.character(df$Descripcion))
summary(df$Descripcion_Length)
hist(df$Descripcion_Length, 
     main = "Histograma de Longitud de Descripciones", 
     xlab = "Longitud de Descripción", ylab = "Frecuencia")

###1.3. Realicen un procesamiento de las descripciones de los textos, para esto
#conviertan las palabras a minúsculas, eliminen los acentos, eliminen los 
#símbolos y los números. Asímismo, eliminen las stopwords más frecuentes.

#Creamos un vector que contenga todas las descripciones, una después de otra.

texto <- sapply(descripciones, paste, collapse = "/n")
texto <- c(texto)

corpus <- Corpus(VectorSource(texto))

#transformar a minúsculas
corpus <- tm_map(corpus, content_transformer(tolower))

#eliminar signos de puntuación/números
corpus <- tm_map(corpus, removePunctuation)

#eliminar numeros
corpus <- tm_map(corpus, removeNumbers)

#eliminar stopwords. hay descripciones en inglés y en francés.

corpus <- tm_map(corpus, removeWords, stopwords("english"))
corpus <- tm_map(corpus, removeWords, stopwords("french"))


###1.4. Creen una matriz del tipo Term Document Matrix que cuente la frecuencia 
#de aparición de cada palabra por documento.

dtm <- TermDocumentMatrix(corpus)
tdm <- as.matrix(dtm)


###1.5. Presenten una nube de palabras que les permita identificar las palabras 
#más frecuentes en los libros de la base de datos. Utilizando la librería 
#Cowplot presente una gráfica que contenga una nube de palabras pero ahora 
#separado por 4 categorías de los libros.

#Nube de palabras para todos los libros.

#Calculamos la frecuencia total por palabra en todas las descripciones:
freq_total <- rowSums(tdm)

#Hacemos la gráfica:
nube_1 <- wordcloud(words = names(freq_total), freq = freq_total,
          max.words = 50, random.order = FALSE, 
          colors = brewer.pal(3, "Dark2"))


#Nube de palabras separada por categorías.

#Colapsamos la base, agrupando por categorías de libros:

textos <- df %>%
  group_by(Categoria) %>%
  summarize(descripciones_concatenadas = paste(Descripcion, collapse = "/n"))

#Calculamos cuáles son las 4 categorías con más libros en la base:

head(sort(table(df$Categoria), decreasing = TRUE), 4)
#       Default     Nonfiction Sequential Art  Add a comment 
#        152            110             75             67 

#Vemos que 2 de las 4 categorías con más libros son "Default" y "Add a comment".
#Como esto no es muy interesante, vamos a saleccionar las 4 variables más
#repetidas, excluyendo éstas dos categorías

head(sort(table(df$Categoria), decreasing = TRUE), 6)
#Default Nonfiction Sequential Art  Add a comment Fiction Young Adult  
#152        110             75             67       65       54  

#Nuestras categorías son, entonces: Nonfiction, Sequential Art, Fiction y
#Young Adult.

#Hacemos las TDM para cada categoría:

#Nonfiction

corpus1 <- Corpus(VectorSource(textos[29,2]))
corpus1 <- tm_map(corpus1, content_transformer(tolower))
corpus1 <- tm_map(corpus1, removePunctuation)
corpus1 <- tm_map(corpus1, removeNumbers)
corpus1 <- tm_map(corpus1, removeWords, stopwords("english"))
corpus1 <- tm_map(corpus1, removeWords, stopwords("french"))

dtm1 <- TermDocumentMatrix(corpus1)
tdm1 <- as.matrix(dtm1)
tdm1 <- rowSums(tdm1)

#Sequential Art

corpus2 <- Corpus(VectorSource(textos[42,2]))
corpus2 <- tm_map(corpus2, content_transformer(tolower))
corpus2 <- tm_map(corpus2, removePunctuation)
corpus2 <- tm_map(corpus2, removeNumbers)
corpus2 <- tm_map(corpus2, removeWords, stopwords("english"))
corpus2 <- tm_map(corpus2, removeWords, stopwords("french"))

dtm2 <- TermDocumentMatrix(corpus2)
tdm2 <- as.matrix(dtm2)
tdm2 <- rowSums(tdm2)

#Fiction

corpus3 <- Corpus(VectorSource(textos[18,2]))
corpus3 <- tm_map(corpus3, content_transformer(tolower))
corpus3 <- tm_map(corpus3, removePunctuation)
corpus3 <- tm_map(corpus3, removeNumbers)
corpus3 <- tm_map(corpus3, removeWords, stopwords("english"))
corpus3 <- tm_map(corpus3, removeWords, stopwords("french"))

dtm3 <- TermDocumentMatrix(corpus3)
tdm3 <- as.matrix(dtm3)
tdm3 <- rowSums(tdm3)

#Young Adult

corpus4 <- Corpus(VectorSource(textos[50,2]))
corpus4 <- tm_map(corpus4, content_transformer(tolower))
corpus4 <- tm_map(corpus4, removePunctuation)
corpus4 <- tm_map(corpus4, removeNumbers)
corpus4 <- tm_map(corpus4, removeWords, stopwords("english"))
corpus4 <- tm_map(corpus4, removeWords, stopwords("french"))

dtm4 <- TermDocumentMatrix(corpus4)
tdm4 <- as.matrix(dtm4)
tdm4 <- rowSums(tdm4)

#Hacemos una nube de palabras para cada categoría:

n1 <- wordcloud(words = names(tdm1), freq = tdm1,
                    max.words = 30, random.order = FALSE, 
                    colors = brewer.pal(3, "Dark2"))

n2 <- wordcloud(words = names(tdm2), freq = tdm2,
                    max.words = 30, random.order = FALSE, 
                    colors = brewer.pal(3, "Dark2"))

n3 <- wordcloud(words = names(tdm3), freq = tdm3,
                    max.words = 30, random.order = FALSE, 
                    colors = brewer.pal(3, "Dark2"))

n4 <- wordcloud(words = names(tdm4), freq = tdm4,
                    max.words = 30, random.order = FALSE, 
                    colors = brewer.pal(3, "Dark2"))

#Hacemos la gráfica

imagen1 <- readPNG('n1.png')
imagen2 <- readPNG('n2.png')
imagen3 <- readPNG('n3.png')
imagen4 <- readPNG('n4.png')

nube_2 <- plot_grid(n1, n2, n3, n4, labels = c('Nonfiction', 'Sequential Art', 
                                               'Fiction', 'Young Adult'),
                    label_size = 12,
                    align = "hv",
                    hjust = 0,
                    vjust = 1,
                    rel_heights = c(1, 1),
                    nrow = 2)

nube_2 <- ggdraw() + draw_image(imagen1, x = 0.1, y = 0.6, width = 0.4, 
                                height = 0.4) +
  draw_image(imagen2, x = 0.5, y = 0.6, width = 0.4, height = 0.4) +
  draw_image(imagen3, x = 0.1, y = 0.1, width = 0.4, height = 0.4) +
  draw_image(imagen4, x = 0.5, y = 0.1, width = 0.4, height = 0.4) +
  draw_plot(nube_2)

#1.6. Realizar un análisis estadístico a través de un modelo de regresión lineal
#que le permita entender la relación entre ciertas covariables asociadas a los 
#libros (elegidas y justificadas por ustedes) y el precio de los libros. 
#Además, deben presentarlo de forma atractiva usando gráficas apropiadas.


#Creamos una nueva columna que tome "Categoría" como una variable multiclase:

df$categoria_factor <- factor(df$Categoria)

#Hacemos el modelo de regresión lineal:
modelo_lineal <- lm(df$Precio ~ Calificacion + `Unidades Disponibles` + 
                      categoria_factor, data = df)
summary(modelo_lineal)

#Graficamos:

modelsummary(modelo_lineal, output = "regresion_lineal.docx", statistic = "p.value", 
             conf_level = 0.9, stars = TRUE,
             notes = "Modelo: Precio = Calificacion + Unidades Disponibles +
             Categoria (multiclase)", 
             title = "Regresión Lineal") #O .docx

grafica_modelo <- modelplot(modelo_lineal) + geom_vline(xintercept = 0, 
                                                        color = "red") +
  labs(title = "Efecto de la Calificación, el Stock y la Categoría en Precio de Libros",
       subtitle = "Datos tomados de: books.toscrape.com",
       x = "Efecto",
       y = "Variable")



# Segundo Punto -----------------------------------------------------------

#De parte del Departamento de Estado de Estados Unidos se les pide crear un mapa
#que les permita identificar todos los países con los cuales Estados Unidos ha 
#estado en conflicto en la guerra fría. Es decir, entre 1945–1989.


#2.1. Realicen un código de R que realice webscraping de Wikipedia para extraer 
#la información de los conflictos desde 1945–1989. Este código debe tener como 
#resultado un DataFrame que contenga una columna con el nombre oficial del país 
#que tuvo conflicto con USA (recuerde que puede ser vencedor o perdedor).

#Establecemos la url
url2 <- "https://en.wikipedia.org/wiki/List_of_wars:_1945%E2%80%931989"

#Extraemos las tablas
batallas <- url2 %>% read_html() %>%
  html_table(fill = TRUE)

#Transformamos objeto a data frame
df1 <- batallas %>% reduce(bind_rows)

#Pre-procesamiento
df1 <- df1 %>% select(c(1:5)) %>%
  na.omit()

#Procesando las fechas
df1$Started <- as.numeric((df1$Started))
df1$Ended <- as.numeric((df1$Ended))

#Cambiar fecha final por año actual

df1$Ended <- ifelse(is.na(df1$Ended), 2024, df1$Ended)

#Eliminando Ruido
df1<- df1[complete.cases(df1),]

#Reconocemos a Estados Unidos en las columnas "Belligerents...(n)"

united_states <- "United_States"
df1.corpus1 <- corpus(df1,text_field = "Belligerents...4")
df1.corpus2 <- corpus(df1,text_field = "Belligerents...5")

#United States es un bigrama, por lo cual debemos tokenizar para n-gramas = 2.
df1.token1 <- tokens_ngrams(tokens(df1.corpus1, what = "word"), n = 2:3)
df1.token2 <- tokens_ngrams(tokens(df1.corpus2, what = "word"), n = 2:3)

us_wars1 <- tokens_select(df1.token1, pattern = united_states, 
                       selection = "keep")

us_wars2 <- tokens_select(df1.token2, pattern = united_states, 
                          selection = "keep")

#Pegamos la información a modo de indicador en el DataFrame original

indicador1 <- as.data.frame(unlist(us_wars1))
indicador2 <- as.data.frame(unlist(us_wars2))
indicador1$row <- substr(gsub("[^0-9]", "" ,rownames(indicador1)),
                        start=1, stop = 4)
indicador2$row <- substr(gsub("[^0-9]", "" ,rownames(indicador2)),
                         start=1, stop = 4)

df1$us_wars1 <- ifelse(rownames(df1) %in% indicador1$row, 1, 0)
df1$us_wars2 <- ifelse(rownames(df1) %in% indicador2$row, 1, 0)

#Filtramos la base, para que contenga solamente los conflictos en los que han
#participado los Estados Unidos.

df1 <- filter(df1, (us_wars1 ==1 | us_wars2==1))

#Creamos una columna con los nombres de los países contra los que Estados
#Unidos ha entrado en guerra, dependiendo de en qué columna se encuentren.

df1$Beligerante <- NA

df1$Beligerante <- ifelse(df1$us_wars1 == 1, df1$Beligerante <- df1$Belligerents...5, 
       df1$Beligerante <- df1$Belligerents...4)

#Extraemos los nombres de estos beligerantes.

#Creamos una lista con los nombres de todos los países

url3 <- "https://www.worldometers.info/geography/alphabetical-list-of-countries/"

paises <- list()

for (i in 1:195){
pais <- read_html(url3) %>%
  html_nodes(xpath = paste0('/html/body/div[2]/div[2]/div[1]/div/div[2]/table/tbody/tr[',i,']/td[2]')) %>%
  html_text()
paises <- append(paises,pais)
}

paises <- unlist(paises)

#Definimos el corpus y tokenizamos los nombres de los países (word y n-gramas)

df1.corpus3 <- corpus(df1,text_field = "Beligerante")
df1.token3 <- tokens(df1.corpus3, what = "word")
df1.token4 <- tokens_ngrams(tokens(df1.corpus3, what = "word"), n = 2:3, 
                            concatenator = " ")

#Extraemos los nombres de los países, basándonos en las dos tokenizaciones, y
#los juntamos en una misma lista.

beligerante1 <- unique(unlist(tokens_select(df1.token3, pattern = paises, 
                          selection = "keep")))
beligerante2 <- unique(unlist(tokens_select(df1.token4, pattern = paises, 
                              selection = "keep")))

beligerantes <- append(beligerante1, beligerante2)

#Creamos el data frame solicitado

df3 <- as.data.frame(unique(unlist(beligerantes)))
write.csv(df3, 'enemigos_usa.csv', row.names = FALSE)


##2.2. Descarguen el shapefile de las fronteras de los países del mundo 
#geoBoundaries y realicen un pegue (left_join) de los datos de los países 
#del shapefile con la base consolidada por webscraping. Para el pegue, 
#deben utilizar el nombre del país.

#Establecemos la proyección

crs <- "-proj = longlat+datum= WGS84"

#Cargamos el shapefile

sf_data <- st_read(dsn = "geoBoundariesCGAZ_ADM0")

#Renombramos las columnas llave para el pegue
names(df3)[names(df3) == 'unique(unlist(beligerantes))'] <- 'country'
names(sf_data)[names(sf_data) == 'shapeName'] <- 'country'


#Pegamos las bases de datos

df4 <- as.data.frame(left_join(df3, sf_data, by = "country"))

#2.3. Presenten una visualización en el mapa del mundo de los países con los 
#que Estados Unidos ha tenido conflictos armados durante esta época. El gráfico 
#debe reflejar estética visual y ser autocontenido. Pueden añadirle información 
#adicional de otros tipos de variables si quieren.

usa <- filter(sf_data, country %in% c("United States"))

mapa_enemigos_usa <- ggplot(data = df4, aes(geometry = geometry)) + 
  geom_sf(data = sf_data) + 
  geom_sf(color = 'black', fill = '#EC7063') + 
  geom_sf(data = usa, fill = '#85C1E9') +
  theme_void() + labs(title = 'Países en Guerra con los Estados Unidos',
       subtitle = "(Período: 1945 - 1989)")+
  theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 14, hjust = 0.5, colour = '#34495E')) + 
  geom_sf_label(data = df4, aes(label = country), size = 2, position = 'jitter',
                alpha = 0.5)