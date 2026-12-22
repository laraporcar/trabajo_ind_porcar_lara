library(tidyverse)
library(rvest)
library(janitor)
install.packages("wesanderson")
library(wesanderson)
install.packages(c("ggrepel", "plotly", "gt"))
#Primero hago un web scrapping de la filmografia de Wes en Wikipedia: 
url <- "https://en.wikipedia.org/wiki/Wes_Anderson_filmography" 
content <- read_html(url)  #Descargo la estrcutura HTML de la web
body_table <- content |> 
     html_elements("body") |>
    html_elements("table") |>
    html_table(fill = TRUE)

map(body_table, names) 

#Guardo las tablas que quiero usar: 
rio::export(body_table[[1]], here::here("datos", "wes_pelis_raw.rds"))
rio::export(body_table[[2]], here::here("datos", "wes_cortos_raw.rds"))
rio::export(body_table[[7]], here::here("datos", "wes_recepcion_raw.rds"))
rio::export(body_table[[8]], here::here("datos", "wes_actores_raw.rds"))

#Importamos y asignamos cada df
pelis_raw     <- rio::import(here::here("datos", "wes_pelis_raw.rds"))
recepcion_raw <- rio::import(here::here("datos", "wes_recepcion_raw.rds"))
actores_raw   <- rio::import(here::here("datos", "wes_actores_raw.rds"))

head(pelis_raw, 5)
head(recepcion_raw, 5)
head(actores_raw[, 1:6], 5) #Hay que limpiar son un jodid* desastre

#LIMPIEZA DE DATOS: 
#TABLA ACTORES
actores <- actores_raw |> 
              select(actor = 1, n_pelis = 15) |>         
                  slice(-1) |>                                
               filter(!str_starts(actor, "\\.")) |>         
            mutate(n_pelis = as.integer(n_pelis)) |>     
               arrange(desc(n_pelis))                       

 head(actores, 10)

 #TABLA RECEPCION 
 recepcion <- recepcion_raw |> 
                rename(rt_raw = 3, mc_raw = 4, budget_raw = 5, box_raw = 6) |> 
             mutate(
                      year = as.integer(Year),
                  rotten_tom  = parse_number(rt_raw),      
                   metacritic  = parse_number(mc_raw),     
                 presupuesto = parse_number(budget_raw),  
#Pasamos todo a millones
     taquilla = if_else(str_detect(box_raw, "million"),
              parse_number(box_raw),
          parse_number(box_raw) / 1e6)) |> 
     select(year, Film, rotten_tom, metacritic, presupuesto, taquilla)
 
 #Unimos pelis y recepcion
 pelis <- pelis_raw |> 
                     mutate(year = as.integer(Year)) |> 
                left_join(recepcion, by = join_by(year, Title == Film)) |> 
               mutate(
                  beneficio = taquilla - presupuesto,
                  rentabilidad = taquilla / presupuesto)
 View(pelis)
 #Voy a comporbar que todo este bien limpio : 
 #Pelis primero: 
 dim(pelis) #hay 13 y 12 columnas filas oki pq hay 13 pelis 
 
 # tipo cada column, 
 glimpse(pelis) 

 #Años y notas en rangos razonables?
 summary(pelis |> select(year, rotten_tom, metacritic, presupuesto, taquilla))
 
 
 #-Actores: 
 #cantos actores hay y hay NA? 28 actores y no hay NA
 dim(actores)
 colSums(is.na(actores))
 
 #actores repetidos?
 actores |> count(actor) |> filter(n > 1) #No
 
 #top 10
 head(actores, 10) #Tiene sentido (me he visto toda la filmografia asi que lo se) 
 
 #Parece que todo esta okey pasamos a los graficos: 
 
 #GRAFICOS: 
 #Actores preferidos: 
 actores |> 
  slice_max(n_pelis, n = 10) |> 
 ggplot(aes(n_pelis, y = reorder(actor, n_pelis), fill = actor)) +
   geom_col() +
  scale_fill_manual(values = wes_palette("GrandBudapest2", n = 12, type= "continuous")) +
   labs(title = "Los favortios de Wes Anderson: Bill Murray contrato indefinido", 
          y = NULL, 
          x = "Núm de peliculas", 
          caption = "Fuente: Wikipedia") +
   theme(legend.position = "none")
 
 #Taquilla vs presupuesto: 
 
 #Datos, solo las películas con presupuesto y taquilla 
 aa <- pelis |> 
  filter(!is.na(presupuesto), !is.na(taquilla)) |>  
  select(Title, year, presupuesto, taquilla) |> 
   mutate(resultado = if_else(taquilla > presupuesto, "Ganó dinero", "Perdió dinero"))
 
 #gráfico for (p in names(wes_palettes)) print(wes_palette(p)) 
 ggplot(aa, aes(x = presupuesto, y = taquilla, color = resultado)) +
   geom_point(size = 3) +
   #Diagonal, los puntos por encima ganaron más de lo que costaron
   geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
   geom_text_repel(aes(label = Title), size = 3, show.legend = FALSE) +
   scale_color_manual(values = wes_palette("AsteroidCity2")[c(5, 1)]) +
   labs(title = "Presupuesto frente a taquilla: qué pelis le salieron rentables",
        x = "Presupuesto (millones de $)",
        y = "Taquilla mundial (millones de $)",
        color = NULL,
        caption = "Fuente: Wikipedia") +
   theme_classic() +
   theme(plot.background  = element_rect(fill = "#FDF6E3"), #pantalla digamos   
         panel.background = element_rect(fill = "#FDF6E3"),#grafico
   legend.background = element_rect(fill = "#FDF6E3", color = NA)) #leyenda fodno  

  #Grafico Critica en el tiempo: 
 bb <- pelis |> 
   select(Title, year, rotten_tom, metacritic)
 bb
 
 bb_largo <- bb |> 
  pivot_longer(cols = c(rotten_tom, metacritic),
             names_to = "fuente",
               values_to = "nota")
bb_largo

bb_largo <- bb_largo |> 
  filter(!is.na(nota))

ggplot(bb_largo, aes(x = year, y = nota, color = fuente)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  scale_color_manual(values = c("rotten_tom" = wes_palette("Moonrise3")[2],
                                "metacritic" = wes_palette("Moonrise3")[3]),
                     labels = c("rotten_tom" = "Rotten Tomatoes",
                                "metacritic" = "Metacritic")) +
  labs(title = "La crítica y Wes Anderson: un bache en 2004 y su mejor etapa en 2009-2014",
       x = NULL,
       y = "Nota (0-100)",
       color = NULL,
       caption = "Fuente: Wikipedia") +
  theme_classic() +
  theme(plot.background  = element_rect(fill = "#FDF6E3"),
        panel.background = element_rect(fill = "#FDF6E3"),
        legend.background = element_rect(fill = "#FDF6E3", color = NA),
        legend.position = "top") +
geom_label_repel(data = bb_largo |> filter(fuente == "rotten_tom"), 
                      aes(label = Title), size = 2, show.legend = FALSE)

#TABLA: FILMOGRAFIA , RESUMEN TODO DINERO Y CRITICA 


#Fotogramas de cada peli
viejos <- c("bottle", "rush", "royal", "aquatic", "darjerin", "fox", "moonrise",
            "budapest", "dogs", "frenchdistap", "asteroys", "henry", "phoemician2")

nuevos <- c("01_bottle_rocket", "02_rushmore", "03_royal_tenenbaums", "04_life_aquatic",
            "05_darjeeling", "06_fantastic_mr_fox", "07_moonrise_kingdom",
            "08_grand_budapest", "09_isle_of_dogs", "10_french_dispatch",
            "11_asteroid_city", "12_henry_sugar", "13_phoenician_scheme")

file.rename(from = file.path("img", paste0(viejos, ".jpeg")),
            to   = file.path("img", paste0(nuevos, ".jpeg")))

list.files("img")

## Las 13 películas

library(tidyverse)
library(gt)

pelis_img <- pelis |> 
  mutate(Title = str_remove_all(Title, "\\[.*?\\]"), #Para quitarle lo de N1
         foto = paste0("img/", nuevos, ".jpeg"))

tabla <- pelis_img |> 
  select(foto, Title, year, presupuesto, taquilla, beneficio, rotten_tom, metacritic) |> 
  gt() |> 
  cols_label(foto = "", Title = "Película", year = "Año",
             presupuesto = "Presupuesto (M$)", taquilla = "Taquilla (M$)",
             beneficio = "Beneficio (M$)", rotten_tom = "Rotten Tomatoes",
             metacritic = "Metacritic") |> 
  text_transform(locations = cells_body(columns = foto),
                 fn = function(x) local_image(filename = x, height = 80)) |> 
  sub_missing(missing_text = "-") |> 
  tab_header(title = "La filmografía de Wes Anderson", subtitle = "Dinero y crítica") |> 
  tab_source_note("Fuente: Wikipedia")

#- Color de fondo de cada fila con la paleta de su película
for (peli in names(colores_pelis)) {
  tabla <- tabla |> 
    tab_style(style = cell_fill(color = colores_pelis[[peli]], alpha = 0.5),
              locations = cells_body(rows = Title == peli))
}

tabla