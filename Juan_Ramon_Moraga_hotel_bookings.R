# ==============================================================================
# TITLE: Visual analytics of hotel bookings data
# AUTHOR: Julià Minguillón
# DATE: September 2026
# ==============================================================================

# NOTE: this tutorial uses R + RStudio + some R packages to show the potential
# of using data visualization for inspecting and analyzing a data set. 
# We strongly recommend you to explore the following links to install software:
# 1) RStudio: https://posit.co/downloads/
# 2) ggplot2: https://ggplot2.tidyverse.org/
# 3) extensions: https://exts.ggplot2.tidyverse.org/gallery/

# -----------------------------
 # PREGUNTAS INICIALES DE LA INVESTIGACION
# --------------------------------------------

# 1. Estacionalidad, 
#¿En cuál época del año re registran mayores reservas hoteleras?

# 2. Duración y procedencia
# ¿De cual país vienen los países que realizaron estancias de mayor duración media?

# 3. Composición familiar y procedencia
# ¿De cuáles países vienen los viajeros que van en familia?


# ------------------------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------------------------

library("ggplot2")
library("ggstatsplot")
library("marimekko")
library("fitdistrplus")
library("MASS")
library("survival")
library("tidyverse")
library("lubridate")
library("countrycode")

# ------------------------------------------------------------------------------
# 2. DATA LOADING AND DIMENSIONS (N x M)
# ------------------------------------------------------------------------------

# We read the dataset in CSV format, with 119,390 rows and 32 columns:
x <- read.csv("hotel_bookings.csv", stringsAsFactors = TRUE)
dim(x)

# ------------------------------------------------------------------------------
# 3. DATA CLEANSING & NUMERICAL VARIABLES
# ------------------------------------------------------------------------------

# First, we'll inspect the data using the summary() function included in R:
summary(x)

# Some unexpected (outliers?) values for several variables can be observed.
# For instance:
# 1) A maximum of 55 in 'adults'
# 2) A maximum of 10 in 'children' (including also missing values)
# 3) A maximum of 10 in 'babies'
# 4) Negative values in the average daily rate ('adr') or very high

# Let's visualize the histogram of the variable 'adults' using ggplot2:
g=ggplot(data = x, aes(x = adults)) +
  geom_histogram(binwidth = 1, colour = "black", fill = "lightgray") +
  theme_light() +
  labs(title = "Distribution of Adults per Booking", x = "Number of Adults", y = "Count")
print(g)

# To analyze extreme values, we can map sorted observations to an index sequence:
g=ggplot(data = data.frame(index = 1:nrow(x), adults = sort(x$adults)), aes(x = index, y = adults)) +
  geom_point(alpha = 0.5, color = "darkblue") +
  theme_light() +
  labs(title = "Sorted Values of Adults", x = "Sorted Index", y = "Number of Adults")
print(g)

# Since this is an integer variable, we can use table() to see precise values:
table(x$adults, useNA="always")

# Remove all rows with reservations for 5 or more adults:
x <- x[x$adults < 5, ]

# Repeat this process with variables 'children' and 'babies' (Threshold < 5)
table(x$children, useNA = "always")
table(x$babies, useNA = "always")

# Replace NAs in children early so filtering doesn't drop them inadvertently
x[is.na(x$children),'children'] <- 0

# Filter out values 5 or greater
x <- x[x$children < 5 & x$babies < 5, ]

# Plot sorted values for 'adr' (average daily rate) using ggplot2:
g=ggplot(data = data.frame(index = 1:nrow(x), adr = sort(x$adr)), aes(x = index, y = adr)) +
  geom_point(alpha = 0.3, color = "darkred") +
  theme_light() +
  labs(title = "Sorted Average Daily Rate (ADR)", x = "Sorted Index", y = "ADR")
print(g)

# Eliminate extreme outliers and unexplained negative values and free stays (0):
x <- x[x$adr > 0 & x$adr < 1000, ]

# Improve the ADR histogram graph (Adequate titles, axis, etc.)
g=ggplot(data = x, aes(x = adr)) + 
  geom_histogram(bins = 60, colour = "white", fill = "steelblue") +
  theme_minimal() +
  labs(
    title = "Distribution of Average Daily Rate (ADR)",
    subtitle = "Cleaned dataset excluding outliers above $1,000",
    x = "Average Daily Rate (Euro)",
    y = "Number of Bookings"
  ) +
  scale_x_continuous(labels = scales::dollar_format(prefix = "€"))
print(g)

# Apply standard operational filters to clean remaining operational noise,
# we remove reservations with no people or for zero days:
x <- x[(x$stays_in_week_nights + x$stays_in_weekend_nights) > 0 & 
       (x$adults + x$children + x$babies) > 0, ]

# Estimate the distribution parameters visually, which are the nearest
# candidates?:
descdist(x$adr)

fit_weibull <- fitdist(x$adr, "weibull")
fit_gamma <- fitdist(x$adr, "gamma")
fit_lognormal <- fitdist(x$adr, "lnorm")

denscomp(list(fit_weibull, fit_gamma, fit_lognormal), main = "Histogram and Theoretical Densities", plotstyle = "ggplot", breaks=100)

cdfcomp(list(fit_weibull, fit_gamma, fit_lognormal), main = "Histogram and Theoretical Densities", plotstyle = "ggplot", breaks=100)

# which distribution fits better?
gofstat(list(fit_weibull, fit_gamma, fit_lognormal), 
         fitnames = c("Weibull", "Gamma", "Lognormal"))
# CONCLUSION : La distribuicon de la gamma es la que mejor  se ajusta
# a las tarifas  hoteles entre las tres  distribuciones analizadas, ya que
# presenta los valores  mas bajos en todos  los indicadores




# ------------------------------------------------------------------------------
# 4. CATEGORICAL VARIABLES
# ------------------------------------------------------------------------------

# Compare cost distribution between City Hotels and Resorts:
g=ggplot(data = x, aes(x = adr, fill = hotel)) + 
  geom_histogram(bins = 50, colour = "black", alpha = 0.7, position = "identity") +
  theme_light() +
  labs(title = "ADR Distribution by Hotel Type", x = "ADR", y = "Count")
print(g)

# Using a violin plot to see density detail alongside boxplot quartiles:
g=ggplot(data = x, aes(x = hotel, y = adr, fill = hotel)) + 
  geom_violin(alpha = 0.5) + 
  geom_boxplot(width = .1, outliers = FALSE) +
  coord_flip() + 
  theme_light() +
  labs(title = "ADR Density Comparison", x = "Hotel Type", y = "ADR")
print(g)

# Automated comparative statistical analysis with ggstatsplot, are 
# there differences in price depending on hotel type?
# Ask an AI how to interpret the results, is there a significant 
# difference between hotel types? 
g=ggbetweenstats(data = x, x = hotel, y = adr, type="nonparametric")
print(g)

# Focus on high-volume tourist origins (countries with at least 1000 bookings)
# NOTE: xx is used as a subset of x, but this naming convention is not
# recommended
# NOTE: some countries are not recognized

x$country=as.character(x$country)

sapply(names(table(x$country)),function(x) { 
  countrycode(x, origin="iso3c", destination="country.name.en")})

x[x$country=="CN",'country']="CHN"
x[x$country=="TMP",'country']="TLS"
x[x$country=="NULL",'country']=NA 

x$country=as.character(droplevels(as.factor(x$country)))

xx <- x %>% group_by(country) %>% mutate(pais = n()) %>% filter(pais >= 1000)
xx$country <- factor(xx$country)

g=ggplot(data = xx, aes(x = reorder(country, -pais))) + 
  geom_bar(stat = "count", aes(fill = hotel)) +
  theme_light() + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  labs(title = "Top Origin Countries (>100 bookings)", x = "Country", y = "Count")
print(g)

# Are there differences in cancellation rates between residents 
# of Portugal (PRT) and the rest? some NAs arise!
x <- x %>% mutate(is_local = 
                  ifelse(country == "PRT", "Portugal Resident", "International"))

g=ggplot(data = x, aes(x = is_local, fill = as.factor(is_canceled))) +
  geom_bar(position = "fill") +
  theme_light() +
  labs(title = "Cancellation Proportions: Local vs International", x = "Guest Origin", y = "Proportion", fill = "Canceled (1=Yes)") +
  scale_y_continuous(labels = scales::percent)
print(g)

# Check relationship between cancellation and hotel types using a marimekko chart:
x$is_canceled <- as.factor(x$is_canceled)

g=ggplot(data = x) + 
  geom_marimekko(aes(fill = hotel),
                 formula = ~ hotel | is_canceled) +
  theme_marimekko() +
  labs(title = "Marimekko Plot: Cancellation by Hotel Type")
print(g)

# Which other type of graph could be used to represent this data?
# A 100% stacked bar chart alternative for clear percentage view
g=ggplot(data = x, aes(x = hotel, fill = is_canceled)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Proportional Cancellation Rate by Hotel Type", x = "Hotel Type", y = "Percentage", fill = "Canceled") +
  scale_y_continuous(labels = scales::percent)
print(g)

# Visualizing cancellation trends by high-volume country (>1000 bookings):
g=ggplot(data = xx) + 
  geom_marimekko(aes(fill = is_canceled),
                 formula = ~ country | is_canceled) +
  theme_marimekko() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  labs(title = "Marimekko: Cancellation by Country")
print(g)

# Improve the previous graph to make it more understandable
country_rates <- xx %>% 
  group_by(country) %>% 
  summarise(cancel_rate = mean(is_canceled == 1), count = n()) %>%
  arrange(-cancel_rate)

xx$country <- factor(xx$country, levels = country_rates$country)

g=ggplot(data = xx) + 
  geom_marimekko(aes(fill = is_canceled),
                 formula = ~ country | is_canceled) +
  geom_marimekko_label(aes(label = paste0(round(after_stat(.proportion) * 100, 1), "%"))) +
  theme_marimekko() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  labs(title = "Sorted Marimekko: Countries Ordered by Cancellation Rate", 
       x = "Country Origin", fill = "Canceled Status")
print(g)

# ------------------------------------------------------------------------------
# 5. TIME-SERIES TRENDS
# ------------------------------------------------------------------------------
# Convert date components into a single timeline using lubridate:
x$dia <- as_date(paste0(x$arrival_date_year, '-', x$arrival_date_month, '-', x$arrival_date_day_of_month))

g=ggplot(data = x, aes(x = dia, color = as.factor(arrival_date_year))) + 
  geom_freqpoly(binwidth = 1) + 
  scale_color_manual(values = c("2015" = "tomato", "2016" = "mediumseagreen", "2017" = "royalblue")) + 
  theme_light() + 
  labs(title = "Daily Booking Arrivals Over Time", x = "Arrival Date", y = "Daily Total", color = "Year")
print(g)

# Improve and split the above graph by hotel type or country of origin:
g=ggplot(data = x, aes(x = dia, color = hotel)) + 
  geom_freqpoly(binwidth = 7) + # Grouped by week for smoother trends
  facet_wrap(~hotel, ncol = 1, scales = "free_y") +
  theme_minimal() + 
  labs(title = "Weekly Arrival Trends Split by Hotel Type", x = "Arrival Date", y = "Weekly Volume") +
  theme(legend.position = "none")
print(g)

# Locating peak volume dates:
max(table(x$dia))
which.max(table(x$dia))
sort(table(x$dia), decreasing = T)[1:10]

# ------------------------------------------------------------------------------
# 6. FEATURE ENGINEERING: RULE-BASED CLASSIFICATION
# ------------------------------------------------------------------------------

# NOTE: stays_in_week_nights and stays_in_weekend_nights are not reliable
x$durada <- x$stays_in_week_nights + x$stays_in_weekend_nights
x$durada_OK=ifelse(x$durada<8,x$durada,"8+")

# 1=Monday, 2=Tuesday, ..., 7=Sunday
x$wdia=wday(x$dia, week_start=1, label=T)

# Relationship between length of stay, type of hotel and day of the week 
g=ggplot(x, aes(x=wdia))+
  geom_histogram(stat="count", alpha=0.8, aes(color=hotel))+facet_grid(hotel ~ durada_OK)
print(g)

g=ggplot(x, aes(x=durada_OK))+
  geom_histogram(stat="count", alpha=0.8, aes(color=hotel))+facet_grid(hotel ~ wdia)
print(g)

# type of stay
x$tipo <- "unknown"
x$tipo[wday(x$dia, week_start=7) %in% c(1,2,3,4,5) & 
       wday(x$dia, week_start=7)-1+x$durada <= 5] <- "work"
x$tipo[wday(x$dia, week_start=7) %in% c(5,6,7) & 
       wday(x$dia, week_start=7)-1+x$durada-4 <= 4] <- "weekend"
x$tipo[wday(x$dia, week_start=7) %in% c(1,7) &
       x$durada==7] <- "1 week package"
x$tipo[x$durada > 7] <- "vacation"

table(x$tipo)

# other possible variations:
#
# traveling with or without kids / time of year
# country of origin, EU vs World

#   ----- ------------------------------------------------------------------------
# 7. ANALISIS PERSONAL
# ----- ---------------------------------------------------------------

# 7.1. Estacionalidad de las reservas

table(x$arrival_date_year, x$arrival_date_month)

# Selecciono el año 2016 porque es el único año completo
 # del conjunto de datos
# represento los datos en orden cronologico
datos2016 <- x[x$arrival_date_year == 2016, ]
ggplot(datos2016, aes(x = factor(arrival_date_month,
                                 levels = month.name))) +
  geom_bar(fill = "steelblue") +
  scale_x_discrete(labels = c("Ene", "Feb", "Mar", "Abr",
                              "May", "Jun", "Jul", "Ago",
                              "Sep", "Oct", "Nov", "Dic")) +
  theme_light() +
  labs(title = "Reservas hoteleras por mes en 2016",
       x = "Mes",
       y = "Número de reservas")


# Comparo la estacionalidad de las reservas según
# el tipo de hotel para validar mi primera conclusión.

ggplot(datos2016, aes(x = factor(arrival_date_month,
                                 levels = month.name),
                      fill = hotel)) +
  geom_bar(position = "dodge") +
  scale_x_discrete(labels = c("Ene", "Feb", "Mar", "Abr",
                              "May", "Jun", "Jul", "Ago",
                              "Sep", "Oct", "Nov", "Dic")) +
  theme_light() +
  labs(title = "Reservas mensuales por tipo de hotel en 2016",
       x = "Mes",
       y = "Número de reservas",
       fill = "Tipo de hotel")

#  Compruebo que octubre es el mes con mayor número
#   de reservas tanto en el hotel urbano como en el
# hotel vacacional durante el año 2016


# Calculo la duración media de las estancias no canceladas
# según el país de procedencia.
# Selecciono los países con al menos 1000 estancias
# para evitar resultados poco representativos.

duracion_pais <- x %>%
  filter(is_canceled == 0, !is.na(country)) %>%
  group_by(country) %>%
  summarise(reservas = n(),
            media_noches = mean(durada)) %>%
  filter(reservas >= 1000) %>%
  arrange(desc(media_noches))

print(duracion_pais)

# Represento la duración media de las estancias
# por país de procedencia en orden descendente.

ggplot(duracion_pais,
       aes(x = reorder(country, media_noches),
           y = media_noches)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  theme_light() +
  labs(title = "Duración media de las estancias por país",
       x = "País de procedencia",
       y = "Número medio de noches")

print(duracion_pais)

# Identifico las reservas familiares por la presencia
# de al menos un niño o un bebé.
# Excluyo las reservas canceladas y selecciono los
# países con al menos 1000 reservas no canceladas.

familias_pais <- x %>%
  filter(is_canceled == 0, !is.na(country)) %>%
  group_by(country) %>%
  summarise(reservas = n(),
            familias = sum(children + babies > 0),
            porcentaje = 100 * familias / reservas) %>%
  filter(reservas >= 1000) %>%
  arrange(desc(porcentaje))

print(familias_pais)

# Represento el porcentaje de reservas familiares
# por país de procedencia en orden descendente.

ggplot(familias_pais,
       aes(x = reorder(country, porcentaje),
           y = porcentaje)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  theme_light() +
  labs(title = "Porcentaje de reservas familiares por país",
       x = "País de procedencia",
       y = "Porcentaje de reservas familiares (%)")


 # ------------------------------------------------------------------------------
# 8. VALIDACION DE HALLAZGOS
# -   -----------------------------------------------------------------------------

# Compruebo si las diferencias de duración media
# se mantienen según el tipo de hotel.

duracion_hotel <- x %>%
  filter(is_canceled == 0,
         country %in% c("IRL", "GBR", "PRT")) %>%
  group_by(country, hotel) %>%
  summarise(reservas = n(),
            media_noches = mean(durada),
            .groups = "drop")

print(duracion_hotel)

ggplot(duracion_hotel,
       aes(x = country, y = media_noches, fill = hotel)) +
  geom_col(position = "dodge") +
  theme_light() +
  labs(title = "Duración media por país y tipo de hotel",
       x = "País de procedencia",
       y = "Número medio de noches",
       fill = "Tipo de hotel")

# Compruebo que los clientes de Irlanda y Reino Unido
# presentan estancias de mayor duración que los de Portugal
# en ambos tipos de hotel.
# Observo que la diferencia es mayor en el hotel vacacional.


# Compruebo si las diferencias en el porcentaje de reservas
# familiares se mantienen según el tipo de hotel.

familias_hotel <- x %>%
  filter(is_canceled == 0,
         country %in% c("BRA", "ESP", "PRT")) %>%
  group_by(country, hotel) %>%
  summarise(reservas = n(),
            porcentaje = 100 * mean(children + babies > 0),
            .groups = "drop")

print(familias_hotel)

ggplot(familias_hotel,
       aes(x = country, y = porcentaje, fill = hotel)) +
  geom_col(position = "dodge") +
  theme_light() +
  labs(title = "Reservas familiares por país y tipo de hotel",
       x = "País de procedencia",
       y = "Porcentaje de reservas familiares (%)",
       fill = "Tipo de hotel")


# Compruebo que Brasil y España presentan un porcentaje
 # de reservas familiares superior al de Portugal
 # en ambos tipos de hotel.
# Observo que en España el porcentaje es muy similar
# entre el hotel urbano y el hotel vacacional.



# ------------------------------------------------------------------------------
# 9. SELECCION Y VALIDACION DE HALLAZGOS
# ------------------------------------------------------------------------------

# hallazgo 1: Estacionalidadd
# Observo que octubre es el mes con mayor número de
 #  reservas en 2016 (6105), frente a enero (2182).
# Compruebo que este resultado se mantiene en ambos
 # tipos de hotel.
# Limitación: analizo únicamente 2016 e incluyo
# las reservas canceladas.

#  hallazgo 2: Duración de las estancias
#  Observo que los clientes procedentes de Irlanda
# permanecen una media de 5,27 noches, frente a
# las 2,60 noches de los clientes de Portugal.
# Compruebo que esta diferencia se mantiene en
# ambos tipos de hotel.
# Limitacion: las variables de duración presentan
# problemas de fiabilidad.

#  hallazgo 3: Composición familiar
# Observo que Brasil (12,53%) y España (11,64%)
# presentan las mayores proporciones de reservas
 # con menores entre los países seleccionados.
# Compruebo que ambos superan a Portugal en los
# dos tipos de hotel.
# Limitación: identifico las familias mediante
# la presencia de niños o bebés.

#  ----------------------------------------------------------------
# 10. EXPLICACION DE LOS DATOS
# --------- ----------------------------------------------------

# IDEA PRINCIPAL
#  Descubro que octubre supera a los meses de verano
#  en número de reservas hoteleras durante 2016.

# PUBLICO DESTINATARIO
# Dirijo mi análisis a los responsables de gestión
# y planificación hotelera.

 # OBJETIVO
# Pretendo mostrar la importancia de adaptar la
# planificación hotelera a las variaciones de la demanda
# y a los diferentes perfiles de los clientes.




# GUION GRAFICO

# Escena 1: Introduccion
# Presento el conjunto de datos y el objetivo de mi analisis.

# Escena 2: Estacionalidad
# Muestro la distribucion mensual de las reservas en 2016.
# Destaco el mes de octubre como el de mayor demanda registrada.

# Escena 3: Duracion de las estancias
# Comparo la duracion media de las estancias segun
# el pais de procedencia de los clientes.

# Escena 4: Composicion familiar y conclusion
# Comparo el porcentaje de reservas con menores por pais.
# Concluyo que la planificacion hotelera debe tener en
# cuenta la estacionalidad y los perfiles de los clientes.


# -----------------------------------------------------
# 11. VISUALIZACION DE LA NARRATIVA FINAL
# ----------------------------------------------------
 
# Destaco octubre con un color diferente para facilitar
# la identificación del mes con mayor número de reservas.

grafico1 <- ggplot(datos2016,
                   aes(x = factor(arrival_date_month, levels = month.name),
                       fill = arrival_date_month == "October")) +
  geom_bar() +
  scale_fill_manual(values = c("steelblue", "darkorange")) +
  scale_x_discrete(labels = c("Ene", "Feb", "Mar", "Abr",
                              "May", "Jun", "Jul", "Ago",
                              "Sep", "Oct", "Nov", "Dic")) +
  theme_light() +
  theme(legend.position = "none") +
  labs(title = "Octubre supera al verano en reservas hoteleras",
       subtitle = "2016: octubre registra 6105 reservas",
       x = "Mes de llegada prevista",
       y = "Número de reservas",
       caption = "Fuente: Hotel Bookings. Incluye cancelaciones.")

print(grafico1)


# Destaco Irlanda y Reino Unido porque presentan
# las mayores duraciones medias entre los países seleccionados.

grafico2 <- ggplot(duracion_pais,
                   aes(x = reorder(country, media_noches),
                       y = media_noches,
                       fill = country %in% c("IRL", "GBR"))) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("steelblue", "darkorange")) +
  theme_light() +
  theme(legend.position = "none") +
  labs(title = "Irlanda y Reino Unido lideran la duración media",
       subtitle = "Irlanda: 5,27 noches frente a Portugal: 2,60",
       x = "País de procedencia",
       y = "Número medio de noches",
       caption = "Fuente: Hotel Bookings. Reservas no canceladas.")

print(grafico2)

# Destaco Brasil y España porque presentan los mayores
# porcentajes de reservas con menores entre los
# países seleccionados.

grafico3 <- ggplot(familias_pais,
                   aes(x = reorder(country, porcentaje),
                       y = porcentaje,
                       fill = country %in% c("BRA", "ESP"))) +
  geom_col() +
  coord_flip() +
  scale_fill_manual(values = c("steelblue", "darkorange")) +
  theme_light() +
  theme(legend.position = "none") +
  labs(title = "Brasil y España destacan en reservas familiares",
       subtitle = "Brasil: 12,53% y España: 11,64%",
       x = "País de procedencia",
       y = "Porcentaje de reservas familiares (%)",
       caption = "Fuente: Hotel Bookings. Reservas no canceladas.")

print(grafico3)

##---------------------------------

# Reúno los tres gráficos para construir una narrativa
# visual sobre la demanda y los perfiles de los clientes.

library("patchwork")

narrativa_final <- (grafico1 / (grafico2 | grafico3)) +
  plot_annotation(
    title = "La demanda hotelera más allá del verano",
    subtitle = "Estacionalidad, duración y composición familiar",
    caption = "Conclusión: conviene adaptar la planificación hotelera a la demanda y a los perfiles de los clientes."
  )

print(narrativa_final)
# Exporto mi narrativa visual con una resolucion


ggsave("Narrativa_Visual_Final.png",
       plot = narrativa_final,
       width = 16,
       height = 12,
       dpi = 150,
       bg = "white")

# --------------------------------


# ------------------------------------------------------------------------------
# 12. UTILIZACION DE INTELIGENCIA ARTIFICIAL Y RESTRICCIONES
# ------------------------------------------------------------------------------

# Utilizo ChatGPT como herramienta de apoyo para resolver
# problemas técnicos, desarrollar código  

# Compruebo las propuestas de la IA mediante la ejecución
# del código en RStudio 
 

# Debido a las restricciones de memoria de Posit Cloud,
# realizo el análisis de distribuciones sin bootstrap.


# ------------------------------------------------------------------------------

# FINAL NOTE: Students should explore adding demographic or economic data
# to complete their own stories. Reference primary workflow design papers 
# can be found here:
# https://ieeexplore.ieee.org/stamp/stamp.jsp?arnumber=10891192