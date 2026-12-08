# Spain macroeconomic analysis | Cebollero & Gimenez (Group 33)
# Run from the repository root: Rscript analysis.R
required <- c("ggplot2", "reshape2", "dplyr")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install packages: ", paste(missing, collapse = ", "))
for (folder in c("figures", "results")) dir.create(folder, showWarnings = FALSE)
inputs <- file.path("data", c("datos.csv", "los_datos_train.csv", "los_datos_test.csv"))
if (!all(file.exists(inputs))) stop("Missing inputs: ", paste(inputs[!file.exists(inputs)], collapse = ", "))
datos <- read.csv(
  file.path("data", "datos.csv"),
  sep = ";",
  colClasses = "character",
  fileEncoding = "latin1",
  check.names = FALSE
)
head(datos)
names(datos)
year_over_year_change <- function(valor) {
  anterior <- dplyr::lag(valor, 4)
  cambio <- ((valor - anterior)/ anterior)*100
  return(cambio)
}
library(ggplot2)
library(reshape2)
library(dplyr)
names(datos) <- c(
  "periodo",
  "pib_indice",
  "ipc_variacion",
  "tasa_desempleo",
  "exportaciones_millones",
  "importacion_millones",
  "visitantes_totales",
  "ipi_desestacionalizado_medio"
)
datos$pib_indice <- gsub(",",".",datos$pib_indice) 
datos$ipc_variacion <- gsub("%","", datos$ipc_variacion)
datos$ipc_variacion <- gsub(",",".", datos$ipc_variacion)
datos$tasa_desempleo <- gsub(",",".", datos$tasa_desempleo)
datos$tasa_desempleo <- gsub("%","",datos$tasa_desempleo)
datos$ipc_variacion <- as.numeric(datos$ipc_variacion)
datos$pib_indice <- as.numeric(datos$pib_indice)
datos$tasa_desempleo <- as.numeric(datos$tasa_desempleo)
datos$exportaciones_millones <- gsub(".","", datos$exportaciones_millones, fixed = TRUE)
datos$importacion_millones <- gsub(".","", datos$importacion_millones, fixed = TRUE)
datos$exportaciones_millones <- as.numeric(datos$exportaciones_millones)
datos$importacion_millones <- as.numeric(datos$importacion_millones)
datos$visitantes_totales <- as.numeric(datos$visitantes_totales)
datos$ipi_desestacionalizado_medio <- gsub(",",".", datos$ipi_desestacionalizado_medio)
datos$ipi_desestacionalizado_medio <- as.numeric(datos$ipi_desestacionalizado_medio)
datos$year <- substr(datos$periodo, 1,4)
datos$year <- as.numeric(datos$year)
datos$trimestre <- substr(datos$periodo, 6,6)
datos$trimestre <- as.numeric(datos$trimestre)
datos <- datos[order(datos$year,datos$trimestre), ]
datos_pib_yoy <- year_over_year_change(datos$pib_indice)
datos$pib_yoy <- datos_pib_yoy
tabla_a <- data.frame(
  indicator = "Pib (índice)",
  mean = mean(datos$pib_indice),
  median = median(datos$pib_indice),
  standard_deviation = sd(datos$pib_indice),
  min = min(datos$pib_indice),
  max = max(datos$pib_indice)
)
fila_ipc <- data.frame(
  indicator = "IPC",
  mean = mean(datos$ipc_variacion),
  median = median(datos$ipc_variacion),
  standard_deviation = sd(datos$ipc_variacion),
  min = min(datos$ipc_variacion),
  max = max(datos$ipc_variacion)
)
tabla_a <- rbind(tabla_a, fila_ipc)

fila_desempleo <- data.frame(
  indicator = "Desempleo",
  mean = mean(datos$tasa_desempleo),
  median = median(datos$tasa_desempleo),
  standard_deviation = sd(datos$tasa_desempleo),
  min = min(datos$tasa_desempleo),
  max = max(datos$tasa_desempleo)
)
tabla_a <- rbind(tabla_a, fila_desempleo)

fila_exportaciones <- data.frame(
  indicator = "Exportaciones",
  mean = mean(datos$exportaciones_millones),
  median = median(datos$exportaciones_millones),
  standard_deviation = sd(datos$exportaciones_millones),
  min = min(datos$exportaciones_millones),
  max = max(datos$exportaciones_millones)
)
tabla_a <- rbind(tabla_a, fila_exportaciones)

fila_importaciones <- data.frame(
  indicator = "Importaciones",
  mean = mean(datos$importacion_millones),
  median = median(datos$importacion_millones),
  standard_deviation = sd(datos$importacion_millones),
  min = min(datos$importacion_millones),
  max = max(datos$importacion_millones)
)
tabla_a <- rbind(tabla_a, fila_importaciones)

fila_visitantes <- data.frame(
  indicator = "visitantes",
  mean = mean(datos$visitantes_totales),
  median = median(datos$visitantes_totales),
  standard_deviation = sd(datos$visitantes_totales),
  min = min(datos$visitantes_totales),
  max = max(datos$visitantes_totales)
)
tabla_a <- rbind(tabla_a, fila_visitantes)

fila_IPI <- data.frame(
  indicator = "IPI",
  mean = mean(datos$ipi_desestacionalizado_medio),
  median = median(datos$ipi_desestacionalizado_medio),
  standard_deviation = sd(datos$ipi_desestacionalizado_medio),
  min = min(datos$ipi_desestacionalizado_medio),
  max = max(datos$ipi_desestacionalizado_medio)
)
tabla_a <- rbind(tabla_a, fila_IPI)

fila_yoy <- data.frame(
  indicator = "PIB_yoy",
  mean = mean(datos$pib_yoy, na.rm = TRUE),
  median = median(datos$pib_yoy, na.rm = TRUE),
  standard_deviation = sd(datos$pib_yoy, na.rm = TRUE),
  min = min(datos$pib_yoy, na.rm = TRUE),
  max = max(datos$pib_yoy, na.rm = TRUE)
)
tabla_a <- rbind(tabla_a, fila_yoy)
datos$fecha <- datos$year + (datos$trimestre -1 )/4
plot_1 <- ggplot(datos, aes(x = fecha, y = pib_indice)) + 
          geom_line(linewidth = 1) + 
          geom_point() + 
          labs(title = "Evolución del PIB en España",
               x = "Año",
               y = "PIB",
               subtitle = "Fuente CSV de aula global para usar en el proyecto final") + 
          theme_minimal()
ggsave("figures/plot_01.png", plot_1, width = 9, height = 5, dpi = 150)
plot_2 <- ggplot(datos, aes(x = fecha, y = ipc_variacion)) + 
  geom_line(linewidth = 1) + 
  geom_point() + 
  labs(title = "Evolución del IPC en España",
       x = "Año",
       y = "IPC",
       subtitle = "Fuente CSV de aula global para usar en el proyecto final") + 
  theme_minimal()
ggsave("figures/plot_02.png", plot_2, width = 9, height = 5, dpi = 150)
plot_3 <- ggplot(datos, aes(x = fecha, y = tasa_desempleo)) + 
  geom_line(linewidth = 1) + 
  geom_point() + 
  labs(title = "Evolución del tasa de desempleo en España",
       x = "Año",
       y = "tasa de desempleo(%)",
       subtitle = "Fuente CSV de aula global para usar en el proyecto final") + 
  theme_minimal()
ggsave("figures/plot_03.png", plot_3, width = 9, height = 5, dpi = 150)
plot_4 <- ggplot(datos, aes(x = fecha, y = exportaciones_millones)) + 
  geom_line(linewidth = 1) + 
  geom_point() + 
  labs(title = "Evolución de las exportaciones en España",
       x = "Año",
       y = "exportaciones en millones de eurors",
       subtitle = "Fuente CSV de aula global para usar en el proyecto final") + 
  theme_minimal()
ggsave("figures/plot_04.png", plot_4, width = 9, height = 5, dpi = 150)
plot_5 <- ggplot(datos, aes(x = fecha, y = importacion_millones)) + 
  geom_line(linewidth = 1) + 
  geom_point() + 
  labs(title = "Evolución de las importaciones en España",
       x = "Año",
       y = "importaciones en millones de euros",
       subtitle = "Fuente CSV de aula global para usar en el proyecto final") + 
  theme_minimal()
ggsave("figures/plot_05.png", plot_5, width = 9, height = 5, dpi = 150)

plot_6 <- ggplot(datos, aes(x = fecha, y = visitantes_totales)) + 
  geom_line(linewidth = 1) + 
  geom_point() + 
  labs(title = "Evolución de visitantes totales en España",
       x = "Año",
       y = "visitantes totales",
       subtitle = "Fuente CSV de aula global para usar en el proyecto final") + 
  theme_minimal()
ggsave("figures/plot_06.png", plot_6, width = 9, height = 5, dpi = 150)

plot_7 <- ggplot(datos, aes(x = fecha, y = ipi_desestacionalizado_medio)) + 
  geom_line(linewidth = 1) + 
  geom_point() + 
  labs(title = "Evolución del IPI en España",
       x = "Año",
       y = "IPI",
       subtitle = "Fuente CSV de aula global para usar en el proyecto final") + 
  theme_minimal()
ggsave("figures/plot_07.png", plot_7, width = 9, height = 5, dpi = 150)

plot_8 <- ggplot(datos, aes(x = pib_indice)) + 
  geom_histogram(bins = 9,
                 fill = "blue",
                 color = "black") + 
  labs(title ="Distribución del PIB en España",
       x = "PIB",
       y = "Frecuencia") + 
  theme_minimal()
ggsave("figures/plot_08.png", plot_8, width = 9, height = 5, dpi = 150)
plot_9 <- ggplot(datos, aes(x = ipc_variacion)) + 
  geom_histogram(bins = 9,
                 fill = "blue",
                 color = "black") + 
  labs(title ="Distribución del IPC en España",
       x = "IPC",
       y = "Frecuencia") + 
  theme_minimal()
ggsave("figures/plot_09.png", plot_9, width = 9, height = 5, dpi = 150)
plot_10 <- ggplot(datos, aes(x = tasa_desempleo)) + 
  geom_histogram(bins = 9,
                 fill = "blue",
                 color = "black") + 
  labs(title ="Distribución del tasa de desempleo en España",
       x = "Tasa desempleo",
       y = "Frecuencia") + 
  theme_minimal()
ggsave("figures/plot_10.png", plot_10, width = 9, height = 5, dpi = 150)
plot_11 <- ggplot(datos, aes(x = exportaciones_millones)) + 
  geom_histogram(bins = 9,
                 fill = "blue",
                 color = "black") + 
  labs(title ="Distribución del exportaciones en millones en España",
       x = "exportaciones en millones",
       y = "Frecuencia") + 
  theme_minimal()
ggsave("figures/plot_11.png", plot_11, width = 9, height = 5, dpi = 150)
plot_12 <- ggplot(datos, aes(x = importacion_millones)) + 
  geom_histogram(bins = 9,
                 fill = "blue",
                 color = "black") + 
  labs(title ="Distribución de las importaciones en millones en España",
       x = "importaciones en millones",
       y = "Frecuencia") + 
  theme_minimal()
ggsave("figures/plot_12.png", plot_12, width = 9, height = 5, dpi = 150)
plot_13 <- ggplot(datos, aes(x = visitantes_totales)) + 
  geom_histogram(bins = 9,
                 fill = "blue",
                 color = "black") + 
  labs(title ="Distribución de los visitantes en España",
       x = "visitantes",
       y = "Frecuencia") + 
  theme_minimal()
ggsave("figures/plot_13.png", plot_13, width = 9, height = 5, dpi = 150)
plot_14 <- ggplot(datos, aes(x = ipi_desestacionalizado_medio)) + 
  geom_histogram(bins = 9,
                 fill = "blue",
                 color = "black") + 
  labs(title ="Distribución del IPI en España",
       x = "IPI",
       y = "Frecuencia") + 
  theme_minimal()
ggsave("figures/plot_14.png", plot_14, width = 9, height = 5, dpi = 150)
plot_15 <- ggplot(datos, aes(x = "All quarters", y = pib_indice)) +
  geom_boxplot() + labs(title = "Distribución del PIB en España", x = NULL, y = "Value") + theme_minimal()
ggsave("figures/plot_15.png", plot_15, width = 9, height = 5, dpi = 150)
plot_16 <- ggplot(datos, aes(x = "All quarters", y = ipc_variacion)) +
  geom_boxplot() + labs(title = "Distribución del IPC en España", x = NULL, y = "Value") + theme_minimal()
ggsave("figures/plot_16.png", plot_16, width = 9, height = 5, dpi = 150)
plot_17 <- ggplot(datos, aes(x = "All quarters", y = tasa_desempleo)) +
  geom_boxplot() + labs(title = "Distribución de la tasa de desempleo en España", x = NULL, y = "Value") + theme_minimal()
ggsave("figures/plot_17.png", plot_17, width = 9, height = 5, dpi = 150)
plot_18 <- ggplot(datos, aes(x = "All quarters", y = exportaciones_millones)) +
  geom_boxplot() + labs(title = "Distribución del exportaciones en España", x = NULL, y = "Value") + theme_minimal()
ggsave("figures/plot_18.png", plot_18, width = 9, height = 5, dpi = 150)
plot_19 <- ggplot(datos, aes(x = "All quarters", y = importacion_millones)) +
  geom_boxplot() + labs(title = "Distribución del importaciones en España", x = NULL, y = "Value") + theme_minimal()
ggsave("figures/plot_19.png", plot_19, width = 9, height = 5, dpi = 150)
plot_20 <- ggplot(datos, aes(x = "All quarters", y = visitantes_totales)) +
  geom_boxplot() + labs(title = "Distribución del visitantes en España", x = NULL, y = "Value") + theme_minimal()
ggsave("figures/plot_20.png", plot_20, width = 9, height = 5, dpi = 150)
plot_21 <- ggplot(datos, aes(x = "All quarters", y = ipi_desestacionalizado_medio)) +
  geom_boxplot() + labs(title = "Distribución del IPI en España", x = NULL, y = "Value") + theme_minimal()
ggsave("figures/plot_21.png", plot_21, width = 9, height = 5, dpi = 150)
matriz <- cor(datos[, c(names(datos)[2:8], "pib_yoy")], use = "complete.obs")
matcor <- melt(matriz)
plot_22 <- ggplot(matcor, aes(x = Var1, y = Var2, fill = value)) + 
  geom_tile() + 
  scale_fill_gradient2(
    low = "red", 
    mid = "white",
    high = "blue",
    midpoint = 0, 
    limits = c(-1,1)
  ) + 
  labs(title = "Correlation_Heatmap") + 
  theme_minimal()
ggsave("figures/plot_22.png", plot_22, width = 9, height = 5, dpi = 150)

datos$semestre <- ifelse(datos$trimestre <= 2, "S1","S2")
datos$año_semestre <- paste(datos$year, datos$semestre, sep = "-")
datos$categoria_pib <- ifelse(datos$pib_yoy > 0, "expansion","recesion")
datos$categoria_inflacion <- ifelse(datos$ipc_variacion < 2,
                                    "baja",
                                    ifelse(datos$ipc_variacion <= 4, "media","alta"))
datos$categoria_inflacion <- factor(datos$categoria_inflacion, 
                                    levels = c("baja","media","alta")
)
media_desempleo <- mean(datos$tasa_desempleo)
desviacion_desempleo <- sd(datos$tasa_desempleo)
limite_bajo <- media_desempleo - 0.5 * desviacion_desempleo
limite_alto <- media_desempleo + 0.5 * desviacion_desempleo

datos$categoria_desempleo <- ifelse(datos$tasa_desempleo < limite_bajo,"bajo",
                                    ifelse(datos$tasa_desempleo > limite_alto, "alto", "medio"))
datos$temporada_turistica <- ifelse(
  datos$trimestre == 3,
  "alta",
  ifelse(datos$trimestre == 2, "media", "baja")
)
turismo_por_año <- group_by(datos,year)
maximos_turismo <- slice_max(turismo_por_año,
                             visitantes_totales,
                             n = 1)
datos_con_pib <- filter(datos, !is.na(categoria_pib))
grupos <- group_by(
  datos_con_pib,
  semestre,
  categoria_pib,
  categoria_desempleo
)

numero_categorias <- summarise(
  grupos,
  numero_trimestres = n(),
  .groups = "drop"
)

numero_categorias
datos$economic_climate <- ifelse(
  is.na(datos$categoria_pib),
  NA,
  ifelse(
    datos$categoria_pib == "recesion" |
      (datos$categoria_desempleo == "alto" &
         datos$categoria_inflacion == "alta"),
    "desfavorable",
    ifelse(
      datos$categoria_pib == "expansion" &
        datos$categoria_desempleo == "bajo",
      "favorable",
      "mixto"
    )
  )
)
datos_con_clima <- filter(datos, !is.na(economic_climate))

grupos_clima <- group_by(
  datos_con_clima,
  año_semestre,
  economic_climate
)

conteo_clima <- summarise(
  grupos_clima,
  numero_trimestres = n(),
  .groups = "drop"
)

conteo_clima
tabla_clima <- xtabs(
  numero_trimestres ~ economic_climate + año_semestre,
  data = conteo_clima
)
plot_23 <- ggplot(conteo_clima,
       aes(x = año_semestre,
           y = numero_trimestres,
           fill = economic_climate)) +
  geom_bar(stat = "identity", color = "black") +
  labs(
    title = "Clima económico por semestre", 
    x = "años",
    y = "número de trimestres"
  ) + 
  theme_minimal() +
  scale_fill_brewer(palette = "Pastel1")
ggsave("figures/plot_23.png", plot_23, width = 9, height = 5, dpi = 150)
trimestres_con_recesion <- filter(datos,pib_yoy < 0)
trimestres_con_recesion
inflacion_superior_3 <- filter(datos, ipc_variacion > 3)
inflacion_superior_3
turismo_temP_alta <- filter(datos, trimestre == 3)

turismo_temP_alta <- select(
  turismo_temP_alta,
  periodo,
  visitantes_totales
)

turismo_temP_alta
datos_por_year <- group_by(datos, year)
ipi_anual <- summarise(
  datos_por_year,
  media_ipi = mean(ipi_desestacionalizado_medio),
  .groups = "drop"
)

ipi_anual
datos <- mutate(
  datos,
  saldo_comercial = exportaciones_millones - importacion_millones
)
datos_comercio_year <- group_by(datos, year)

saldo_anual <- summarise(
  datos_comercio_year,
  saldo_medio = mean(saldo_comercial),
  .groups = "drop"
)
saldo_anual <- arrange(saldo_anual, desc(saldo_medio))

saldo_anual

train <- read.delim(
  "data/los_datos_train.csv",
  sep = ";",
  colClasses = "character",
  fileEncoding = "latin1",
  check.names = FALSE
)

test <- read.delim(
  "data/los_datos_test.csv",
  sep = ";",
  colClasses = "character",
  fileEncoding = "latin1",
  check.names = FALSE
)
names(train) <- c(
  "periodo",
  "pib_indice",
  "ipc_variacion",
  "tasa_desempleo",
  "exportaciones_millones",
  "importacion_millones",
  "visitantes_totales",
  "ipi_desestacionalizado_medio"
)
names(test) <- c(
  "periodo",
  "ipc_variacion",
  "tasa_desempleo",
  "exportaciones_millones",
  "importacion_millones",
  "visitantes_totales",
  "ipi_desestacionalizado_medio"
)
train$pib_indice <- gsub(",", ".", train$pib_indice)

train$pib_indice <- as.numeric(train$pib_indice)
train$ipc_variacion <- gsub("%", "", train$ipc_variacion)
train$ipc_variacion <- gsub(",", ".", train$ipc_variacion)
train$ipc_variacion <- as.numeric(train$ipc_variacion)
train$tasa_desempleo <- gsub("%", "", train$tasa_desempleo)
train$tasa_desempleo <- gsub(",", ".", train$tasa_desempleo)
train$tasa_desempleo <- as.numeric(train$tasa_desempleo)
test$ipc_variacion <- gsub("%", "", test$ipc_variacion)
test$ipc_variacion <- gsub(",", ".", test$ipc_variacion)
test$ipc_variacion <- as.numeric(test$ipc_variacion)
test$tasa_desempleo <- gsub("%", "", test$tasa_desempleo)
test$tasa_desempleo <- gsub(",", ".", test$tasa_desempleo)
test$tasa_desempleo <- as.numeric(test$tasa_desempleo)
train$exportaciones_millones <- gsub(
  ".", "", train$exportaciones_millones, fixed = TRUE
)
train$exportaciones_millones <- as.numeric(train$exportaciones_millones)

train$importacion_millones <- gsub(
  ".", "", train$importacion_millones, fixed = TRUE
)
train$importacion_millones <- as.numeric(train$importacion_millones)
test$exportaciones_millones <- gsub(
  ".", "", test$exportaciones_millones, fixed = TRUE
)
test$exportaciones_millones <- as.numeric(test$exportaciones_millones)
test$importacion_millones <- gsub(
  ".", "", test$importacion_millones, fixed = TRUE
)
test$importacion_millones <- as.numeric(test$importacion_millones)
train$visitantes_totales <- as.numeric(train$visitantes_totales)

test$visitantes_totales <- as.numeric(test$visitantes_totales)
train$ipi_desestacionalizado_medio <- gsub(
  ",", ".", train$ipi_desestacionalizado_medio
)
train$ipi_desestacionalizado_medio <- as.numeric(
  train$ipi_desestacionalizado_medio
)
test$ipi_desestacionalizado_medio <- gsub(
  ",", ".", test$ipi_desestacionalizado_medio
)
test$ipi_desestacionalizado_medio <- as.numeric(
  test$ipi_desestacionalizado_medio
)
train$year <- substr(train$periodo, 1, 4)
train$year <- as.numeric(train$year)
train$trimestre <- substr(train$periodo, 6, 6)
train$trimestre <- as.numeric(train$trimestre)
test$year <- substr(test$periodo, 1, 4)
test$year <- as.numeric(test$year)
test$trimestre <- substr(test$periodo, 6, 6)
test$trimestre <- as.numeric(test$trimestre)
train <- train[order(train$year, train$trimestre), ]
test <- test[order(test$year, test$trimestre), ]
train$pib_yoy <- year_over_year_change(train$pib_indice)
train_util <- filter(train, !is.na(pib_yoy))
entrenamiento <- filter(train_util, year < 2024)
validacion <- filter(train_util, year == 2024)




modelo_1 <- lm(
  pib_yoy ~ tasa_desempleo + ipi_desestacionalizado_medio,
  data = entrenamiento
)
summary(modelo_1)
predicciones_1 <- predict(
  modelo_1,
  newdata = validacion
)
rmse_1 <- sqrt(
  mean((validacion$pib_yoy - predicciones_1)^2)
)

rmse_1
modelo_2 <- lm(
  pib_yoy ~ ipi_desestacionalizado_medio,
  data = entrenamiento
)

summary(modelo_2)

predicciones_2 <- predict(modelo_2, newdata = validacion)

rmse_2 <- sqrt(
  mean((validacion$pib_yoy - predicciones_2)^2)
)

comparacion_modelos <- data.frame(
  modelo = c("Desempleo e IPI", "Solo IPI"),
  RMSE = c(rmse_1, rmse_2)
)

comparacion_modelos
train$ipi_yoy <- year_over_year_change(
  train$ipi_desestacionalizado_medio
)
train_util <- filter(train, !is.na(pib_yoy), !is.na(ipi_yoy))
entrenamiento <- filter(train_util, year < 2024)
validacion <- filter(train_util, year == 2024)
modelo_3 <- lm(
  pib_yoy ~ ipi_yoy,
  data = entrenamiento
)

summary(modelo_3)
predicciones_3 <- predict(modelo_3, newdata = validacion)

rmse_3 <- sqrt(
  mean((validacion$pib_yoy - predicciones_3)^2)
)
comparacion_modelos <- data.frame(
  modelo = c("Desempleo e IPI", "Solo IPI", "IPI interanual"),
  RMSE = c(rmse_1, rmse_2, rmse_3)
)

comparacion_modelos
if (any(!is.finite(comparacion_modelos$RMSE))) stop("Non-finite validation RMSE")
model_formulas <- list(formula(modelo_1), formula(modelo_2), formula(modelo_3))
best_model <- which.min(comparacion_modelos$RMSE)
modelo_final <- lm(model_formulas[[best_model]], data = train_util)
ipi_completo <- rbind(
  train[c("periodo", "year", "trimestre", "ipi_desestacionalizado_medio")],
  test[c("periodo", "year", "trimestre", "ipi_desestacionalizado_medio")]
)
ipi_completo <- ipi_completo[
  order(ipi_completo$year, ipi_completo$trimestre),
]
ipi_completo$ipi_yoy <- year_over_year_change(
  ipi_completo$ipi_desestacionalizado_medio
)
test$ipi_yoy <- ipi_completo$ipi_yoy[
  match(test$periodo, ipi_completo$periodo)
]
test$pib_yoy_pred <- predict(
  modelo_final,
  newdata = test
)
predicciones_finales <- data.frame(
  Period = test$periodo,
  pib_yoy_pred = test$pib_yoy_pred
)

predicciones_finales
ipi_base <- tail(train$ipi_yoy, 1)

ipi_base
escenarios <- data.frame(
  escenario = c("Base", "Optimista", "Pesimista"),
  ipi_yoy = c(ipi_base, ipi_base + 2, ipi_base - 2)
)
escenarios$tasa_desempleo <- tail(train$tasa_desempleo, 1)
escenarios$ipi_desestacionalizado_medio <- tail(train$ipi_desestacionalizado_medio, 1) * c(1, 1.02, 0.98)
# IPI-level models use relative level shocks; the growth model uses percentage-point shocks.
if (best_model != 3) escenarios$ipi_yoy <- NA_real_
escenarios$pib_yoy_pred <- predict(
  modelo_final,
  newdata = escenarios
)

escenarios

write.csv(
  predicciones_finales,
  file = "results/predictions.csv",
  row.names = FALSE
)

write.csv(tabla_a, "results/descriptive_statistics.csv", row.names = FALSE)
write.csv(comparacion_modelos, "results/model_comparison.csv", row.names = FALSE)
write.csv(escenarios, "results/scenarios.csv", row.names = FALSE)
