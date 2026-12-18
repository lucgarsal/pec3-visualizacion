# ==============================================================================
# TITLE: Visual analytics of hotel bookings data
# AUTHOR: Julià Minguillón
# ADAPTED BY: Lucía García Salido (student mail: lgarciasali@uoc.edu)
# DATE: December 2026
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. PREGUNTAS E HIPÓTESIS INICIALES (formuladas antes de la exploración)
# ------------------------------------------------------------------------------
# P1: ¿Cómo varían la tarifa media diaria (adr) y el volumen de reservas
#     efectivas (no canceladas) a lo largo del año según el tipo de hotel?
#     Hipótesis: el Resort Hotel mostrará una marcada estacionalidad estival,
#     con picos de adr en julio y agosto, mientras que el City Hotel mantendrá
#     un volumen de reservas y unos precios más estables durante todo el año.
#
# P2: ¿Cómo influyen la antelación de la reserva (lead_time) y el tipo de
#     depósito (deposit_type) en la tasa de cancelación dentro de cada segmento
#     de mercado (market_segment)?
#     Hipótesis: cuanto mayor sea la antelación, mayor será la tasa de
#     cancelación; además, las reservas con depósito no reembolsable
#     (Non Refund) se cancelarán claramente menos que las reservas sin
#     depósito (No Deposit).
#
# P3: ¿Qué relación existe entre la procedencia del cliente (country), su
#     patrón de estancia (duración y reparto entre noches laborables y de fin
#     de semana) y el número de peticiones especiales
#     (total_of_special_requests), y cómo se vincula todo ello con la
#     cancelación?
#     Hipótesis: los clientes internacionales y quienes realizan más peticiones
#     especiales tendrán estancias más largas, que combinan noches laborables y
#     de fin de semana, y cancelarán notablemente menos que los clientes
#     residentes en Portugal sin peticiones adicionales.
# ------------------------------------------------------------------------------


# NOTE: this tutorial uses R + RStudio + some R packages to show the potential
# of using data visualization for inspecting and analyzing a data set. 
# We strongly recommend you to explore the following links to install software:
# 1) RStudio: https://posit.co/downloads/
# 2) ggplot2: https://ggplot2.tidyverse.org/
# 3) extensions: https://exts.ggplot2.tidyverse.org/gallery/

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

# Comprobaciones previas a la limpieza de 'adults':
# ¿Las reservas con 5 o más adultos corresponden al segmento de grupos?
table(x$market_segment[x$adults >= 5])
# ¿Las reservas con 0 adultos incluyen niños o están vacías?
table(children = x$children[x$adults == 0], useNA = "always")

# Remove all rows with reservations for 5 or more adults:
n0 <- nrow(x)
x <- x[x$adults < 5, ]
n1 <- nrow(x)
n0 - n1   # reservas eliminadas por el filtro de adultos



# Repeat this process with variables 'children' and 'babies' (Threshold < 5)
table(x$children, useNA = "always")
table(x$babies, useNA = "always")

# Replace NAs in children early so filtering doesn't drop them inadvertently
x[is.na(x$children),'children'] <- 0

# Filter out values 5 or greater
x <- x[x$children < 5 & x$babies < 5, ]
n2 <- nrow(x)
n1 - n2   # reservas eliminadas por el filtro de niños y bebés

# Eliminar reservas inconsistentes: menores (niños o bebés) sin ningún adulto
x <- x[!(x$adults == 0 & (x$children > 0 | x$babies > 0)), ]
n2b <- nrow(x)
n2 - n2b   # reservas eliminadas por inconsistencia (0 adultos con menores)



# Plot sorted values for 'adr' (average daily rate) using ggplot2:
g=ggplot(data = data.frame(index = 1:nrow(x), adr = sort(x$adr)), aes(x = index, y = adr)) +
  geom_point(alpha = 0.3, color = "darkred") +
  theme_light() +
  labs(title = "Sorted Average Daily Rate (ADR)", x = "Sorted Index", y = "ADR")
print(g)

# Comprobaciones previas al filtro de ADR:
sum(x$adr < 0)                                   # tarifas negativas
sum(x$adr == 0)                                  # estancias con tarifa 0
table(x$market_segment[x$adr == 0])              # ¿a qué segmento pertenecen?
x[x$adr >= 1000, c("hotel", "adr", "adults", "stays_in_week_nights",
                   "stays_in_weekend_nights", "market_segment")]   # valores extremos
n3 <- nrow(x)

# Eliminate extreme outliers and unexplained negative values and free stays (0):
x <- x[x$adr > 0 & x$adr < 1000, ]
n4 <- nrow(x); n3 - n4   # reservas eliminadas por el filtro de ADR

# Improve the ADR histogram graph (Adequate titles, axis, etc.)
g=ggplot(data = x, aes(x = adr)) + 
  geom_histogram(bins = 60, colour = "white", fill = "steelblue") +
  theme_minimal() +
  labs(
    title = "Distribution of Average Daily Rate (ADR)",
    #subtitle = "Cleaned dataset excluding outliers above $1,000",
    subtitle = "Dataset depurado: excluye tarifas ≤ 0 € y ≥ 1.000 €",
    x = "Average Daily Rate (Euro)",
    y = "Number of Bookings"
  ) +
  scale_x_continuous(labels = scales::dollar_format(prefix = "€"))
print(g)

# Apply standard operational filters to clean remaining operational noise,
# we remove reservations with no people or for zero days:
n5 <- nrow(x)
x <- x[(x$stays_in_week_nights + x$stays_in_weekend_nights) > 0 & 
         (x$adults + x$children + x$babies) > 0, ]
n6 <- nrow(x); n5 - n6   # reservas eliminadas por 0 noches o 0 personas

# Estimate the distribution parameters visually, which are the nearest
# candidates?:
descdist(x$adr, boot = 1000)

fit_weibull <- fitdist(x$adr, "weibull")
fit_gamma <- fitdist(x$adr, "gamma")
fit_lognormal <- fitdist(x$adr, "lnorm")

denscomp(list(fit_weibull, fit_gamma, fit_lognormal), main = "Histogram and Theoretical Densities", plotstyle = "ggplot", breaks=100)

cdfcomp(list(fit_weibull, fit_gamma, fit_lognormal), main = "Histogram and Theoretical Densities", plotstyle = "ggplot", breaks=100)

# which distribution fits better?
gofstat(list(fit_weibull, fit_gamma, fit_lognormal), 
         fitnames = c("Weibull", "Gamma", "Lognormal"))
         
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

# P1: ADR mediana por mes y tipo de hotel
x$arrival_date_month <- factor(x$arrival_date_month, levels = month.name)

g <- ggplot(x, aes(x = arrival_date_month, y = adr, fill = hotel)) +
  geom_boxplot(outliers = FALSE) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "ADR por mes de llegada y tipo de hotel",
       x = "Mes de llegada", y = "ADR (€)", fill = "Hotel")
print(g)

# P1 (comprobación 1): ¿se mantiene el patrón de ADR en cada año?
g <- ggplot(x, aes(x = arrival_date_month, y = adr, fill = hotel)) +
  geom_boxplot(outliers = FALSE) +
  facet_wrap(~ arrival_date_year, ncol = 1) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "ADR por mes, tipo de hotel y año",
       x = "Mes de llegada", y = "ADR (€)", fill = "Hotel")
print(g)

# P1 (comprobación 2): volumen medio mensual de reservas no canceladas
# (media por año disponible, para corregir que jul.-ago. aparecen 3 veces)
vol <- x %>%
  filter(is_canceled == 0) %>%
  count(hotel, arrival_date_year, arrival_date_month) %>%
  group_by(hotel, arrival_date_month) %>%
  summarise(reservas_media = mean(n), .groups = "drop")

g <- ggplot(vol, aes(x = arrival_date_month, y = reservas_media,
                     colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) + geom_point() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Reservas efectivas medias por mes y tipo de hotel",
       x = "Mes de llegada", y = "Reservas no canceladas (media anual)",
       colour = "Hotel")
print(g)

# P1 (comprobación 3): pernoctaciones efectivas medias por mes (no solo llegadas)
noches <- x %>%
  filter(is_canceled == 0) %>%
  mutate(n_noches = stays_in_week_nights + stays_in_weekend_nights) %>%
  group_by(hotel, arrival_date_year, arrival_date_month) %>%
  summarise(noches = sum(n_noches), estancia_media = mean(n_noches),
            .groups = "drop") %>%
  group_by(hotel, arrival_date_month) %>%
  summarise(noches_media = mean(noches),
            estancia_media = mean(estancia_media), .groups = "drop")

g <- ggplot(noches, aes(x = arrival_date_month, y = noches_media,
                        colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) + geom_point() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Pernoctaciones efectivas medias por mes y tipo de hotel",
       x = "Mes de llegada", y = "Noches reservadas (media anual)",
       colour = "Hotel")
print(g)

# Estancia media (noches por reserva) por mes y tipo de hotel
noches %>%
  select(hotel, arrival_date_month, estancia_media) %>%
  pivot_wider(names_from = hotel, values_from = estancia_media)

# P1 (comprobación 4): volumen por año, para ver si 2015 distorsiona la media
g <- x %>%
  filter(is_canceled == 0) %>%
  count(hotel, arrival_date_year, arrival_date_month) %>%
  ggplot(aes(x = arrival_date_month, y = n, colour = hotel, group = hotel)) +
  geom_line() + geom_point() +
  facet_wrap(~ arrival_date_year, ncol = 1) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Reservas efectivas por mes, hotel y año",
       x = "Mes de llegada", y = "Reservas no canceladas", colour = "Hotel")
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

# P3 (comprobación): ¿se mantiene la diferencia local/internacional
# dentro de cada hotel, segmento de mercado y tipo de depósito?
x_p3 <- x %>% filter(!is.na(is_local))

# 1) Tasa de cancelación por hotel y origen
print(
  x_p3 %>% group_by(hotel, is_local) %>%
    summarise(tasa_cancel = round(mean(is_canceled == "1"), 3), n = n(),
              .groups = "drop")
)

# 2) Tasa de cancelación por segmento de mercado y origen
print(
  x_p3 %>% group_by(market_segment, is_local) %>%
    summarise(tasa_cancel = round(mean(is_canceled == "1"), 3), n = n(),
              .groups = "drop") %>%
    pivot_wider(names_from = is_local, values_from = c(tasa_cancel, n))
)

# 3) Composición: reparto de locales e internacionales por tipo de depósito
print(table(x_p3$is_local, x_p3$deposit_type))

# 4) Tasa de cancelación por tipo de depósito y origen (P2/P3)
# Expectativa previa (P2): las reservas con depósito no reembolsable (Non Refund)
# deberían presentar la tasa de cancelación más baja en ambos grupos, dado que
# penalizan económicamente la cancelación. Dentro de cada modalidad de depósito
# se mantendría una brecha moderada, con tasas algo superiores entre los
# residentes en Portugal que entre los clientes internacionales.
print(
  x_p3 %>% group_by(deposit_type, is_local) %>%
    summarise(tasa_cancel = round(mean(is_canceled == "1"), 3), n = n(),
              .groups = "drop")
)

# P2: ¿qué caracteriza a las reservas no reembolsables?
nr <- x_p3 %>% filter(deposit_type == "Non Refund")

# Segmento y canal
print(table(nr$market_segment))
print(table(nr$customer_type))

# Antelación comparada con el resto
print(tapply(x_p3$lead_time, x_p3$deposit_type, median))

# ¿Se cancelan en fechas concentradas (cancelaciones masivas)?
print(head(sort(table(nr$reservation_status_date[nr$is_canceled == "1"]),
                decreasing = TRUE), 10))
# P2 (antelación): tasa de cancelación por tramos de antelación,
# solo reservas sin depósito (excluye la distorsión de los cupos)
antel <- x %>%
  filter(deposit_type == "No Deposit") %>%
  mutate(tramo = cut(lead_time, breaks = c(-1, 7, 30, 90, 180, 365, Inf),
                     labels = c("0-7", "8-30", "31-90", "91-180", "181-365", ">365"))) %>%
  group_by(hotel, tramo) %>%
  summarise(tasa_cancel = mean(is_canceled == "1"), n = n(), .groups = "drop")

print(antel)

g <- ggplot(antel, aes(x = tramo, y = tasa_cancel, colour = hotel, group = hotel)) +
  geom_line(linewidth = 1) + geom_point(aes(size = n)) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  theme_minimal() +
  labs(title = "Tasa de cancelación según la antelación (reservas sin depósito)",
       x = "Antelación (días)", y = "Tasa de cancelación",
       colour = "Hotel", size = "Reservas")
print(g)

# xx se creó antes de convertir is_canceled en factor: lo convertimos también aquí
xx$is_canceled <- as.factor(xx$is_canceled)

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

# ¿Qué hay detrás del pico del 05/12/2015?
x %>% filter(dia == as.Date("2015-12-05")) %>%
  count(hotel, market_segment, deposit_type, is_canceled)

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

# P3 (patrón de estancia y peticiones especiales según origen)
x_p3b <- x %>% filter(!is.na(is_local))

# Estancia y peticiones especiales por origen
print(
  x_p3b %>% group_by(is_local) %>%
    summarise(estancia_mediana = median(durada),
              estancia_media   = round(mean(durada), 2),
              peticiones_media = round(mean(total_of_special_requests), 2),
              n = n())
)

# Tipo de estancia por origen (% por fila)
print(round(prop.table(table(x_p3b$is_local, x_p3b$tipo), 1) * 100, 1))

# Tasa de cancelación según el número de peticiones especiales y origen
print(
  x_p3b %>%
    mutate(peticiones = ifelse(total_of_special_requests >= 3, "3+",
                               as.character(total_of_special_requests))) %>%
    group_by(peticiones, is_local) %>%
    summarise(tasa_cancel = round(mean(is_canceled == "1"), 3), n = n(),
              .groups = "drop") %>%
    pivot_wider(names_from = is_local, values_from = c(tasa_cancel, n))
)

# other possible variations:
#
# traveling with or without kids / time of year
# country of origin, EU vs World

# ------------------------------------------------------------------------------

# FINAL NOTE: Students should explore adding demographic or economic data
# to complete their own stories. Reference primary workflow design papers 
# can be found here:
# https://ieeexplore.ieee.org/stamp/stamp.jsp?arnumber=10891192