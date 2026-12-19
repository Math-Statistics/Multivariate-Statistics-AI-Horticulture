# =============================================================================
# MODULO 1 | CASO 1: DEL ENSAYO DE TOMATE A LA MATRIZ DE DATOS
# =============================================================================
# Curso: De la Parcela al Algoritmo: Estadística Multivariada e IA con RStudio y Python en Horticultura.
# Autor del repositorio académico: Mauricio Maguiña Melgar.
# Objetivo: reconocer unidades experimentales, identificadores, respuestas,
# predictores y metadatos, auditar una base auténtica y explorarla con EDA.
# Fuente: Carucci et al. (2024), Data in Brief, 53, 110225.
# Dataset CC BY 4.0: https://doi.org/10.17632/h293p9hyxt.2
# Artículo: https://doi.org/10.1016/j.dib.2024.110225
# Base: Mod1_Caso1.xlsx (sin modificar).


# Preparación del entorno ----

# Instalar los paquetes una sola vez en la consola de RStudio. GGally es opcional para una matriz gráfica más elaborada; el código incluye una alternativa en R base. Para generar el documento HTML desde R Markdown, instalar también rmarkdown y knitr.

install.packages(c("readxl", "dplyr", "tidyr", "ggplot2",
                    "GGally","corrplot","rmarkdown", "knitr"))

paquetes <- c("readxl", "dplyr", "tidyr", "ggplot2")
faltan <- paquetes[!vapply(paquetes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltan) > 0) {
  stop("Instala primero estos paquetes: ", paste(faltan, collapse = ", "))
}


# Código 1. Importación de librerías ----

# readxl lee Excel, dplyr y tidyr estructuran datos, y ggplot2 genera gráficos estadísticos.

library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)

theme_set(theme_minimal(base_size = 12))


# Código 2. Localización del archivo e identificación de las hojas ----

# Guarda el archivo original en la misma carpeta del código, o conserva el directorio Data de Module-01 en el repositorio. Si ninguna ruta coincide, puedes seleccionarlo manualmente en una sesión interactiva de RStudio. En una ejecución no interactiva, configura la ruta antes de compilar.

rutas <- c("Mod1_Caso1.xlsx",
           "../Data/Mod1_Caso1.xlsx",
           "Module-01/Data/Mod1_Caso1.xlsx")
archivo <- rutas[file.exists(rutas)][1]

if (is.na(archivo)) {
  if (interactive()) {
    archivo <- file.choose()
  } else {
    stop("No se encuentra Mod1_Caso1.xlsx. Verifica la carpeta de trabajo.")
  }
}

cat("Archivo:", archivo, "\n")
print(excel_sheets(archivo))


# Código 3. Lectura de las hojas seleccionadas ----

# Respeta los nombres exactos: metadata, Experiment y Crop.

metadata <- read_excel(archivo, sheet = "metadata")
experimento <- read_excel(archivo, sheet = "Experiment")
cultivo <- read_excel(archivo, sheet = "Crop")

print(head(metadata))
print(head(experimento))
print(head(cultivo))


# Código 4. Exploración de la matriz ----

# Una fila en Experiment identifica una combinación experimental; una fila de Crop corresponde a una repetición o parcela. La clave de Crop es la combinación (ID, REP).

cat("metadata:", dim(metadata), "\n")
cat("Experiment:", dim(experimento), "\n")
cat("Crop:", dim(cultivo), "\n")

str(cultivo)
print(head(cultivo))
print(tail(cultivo))
print(names(cultivo))


# Código 5. Integración de las bases ----

# Une Crop con Experiment mediante ID. Valida la clave antes de unir y verifica que no se pierdan ni se multipliquen parcelas.

stopifnot(!anyNA(experimento$ID), !anyNA(cultivo$ID))
stopifnot(anyDuplicated(experimento$ID) == 0L)
stopifnot(anyDuplicated(cultivo[c("ID", "REP")]) == 0L)
stopifnot(all(cultivo$ID %in% experimento$ID))

datos <- left_join(cultivo, experimento, by = "ID")

stopifnot(nrow(datos) == nrow(cultivo))
print(dim(datos))
print(head(datos))

orden_riego <- c("0%", "50%", "75%", "100%",
                 "507550%", "5010050%", "7510075%", "7550%")
stopifnot(all(datos$IRR_M %in% orden_riego))

datos <- datos |>
  mutate(ID = factor(ID),
         REP = factor(REP),
         CV = factor(CV),
         IRR_M = factor(IRR_M, levels = orden_riego))

colores_riego <- setNames(
  c("#506D84", "#65A8C4", "#319A89", "#E6AA56",
    "#9B7DBC", "#E07B73", "#97B65E", "#B3896B"),
  orden_riego
)


# Actividad del módulo: auditoría y diccionario de variables ----

# Esta sección complementa los códigos originales de Python y corresponde directamente al resultado de aprendizaje. Los nombres de hojas vacíos en metadata continúan la hoja anterior. T_TOT, presente en metadata, no coincide con Y_TOT en Crop: se registra la discrepancia sin alterar el archivo Excel. REP se trata como identificador de repetición, IRR_M como categoría nominal y YEAR como factor temporal aunque se almacene en forma numérica. Las unidades q son las declaradas por el archivo; no se convierten a t/ha sin comprobar su significado. El pH es una medida logarítmica, no una escala de razón.

cat("Parcelas:", nrow(datos), "\n")
cat("Identificadores experimentales:", n_distinct(datos$ID), "\n")
cat("Campañas agrícolas:", n_distinct(datos$YEAR), "\n")
cat("Regímenes de riego:", n_distinct(datos$IRR_M), "\n")
cat("Duplicados completos en Crop:", sum(duplicated(cultivo)), "\n")
cat("Duplicados de la clave ID-REP:",
    sum(duplicated(cultivo[c("ID", "REP")])), "\n")

diccionario <- metadata |>
  fill(Sheet, .direction = "down") |>
  filter(Sheet %in% c("Experiment", "Crop"), !is.na(Variable)) |>
  transmute(Hoja = Sheet, Variable_original = Variable, Variable = Variable,
            Descripcion = Description, Tipo_fuente = Type, Unidad = Unit)

diccionario$Variable[diccionario$Hoja == "Crop" &
                     diccionario$Variable == "T_TOT"] <- "Y_TOT"

escalas <- c(ID = "Nominal", REP = "Nominal", YEAR = "Intervalo",
             CV = "Nominal", TRANS = "Fecha (diferencias en dias)",
             HARV = "Fecha (diferencias en dias)", IRR_M = "Nominal",
             Y_M = "Razón", Y_G = "Razón", Y_ROT = "Razón",
             Y_TOT = "Razón", FW = "Razón", BRIX = "Razón (concentración equivalente)",
             pH = "Logarítmica (intervalos interpretables)",
             T_ACID = "Razón", RED = "Intervalo (coordenada de color)",
             YELLOW = "Intervalo (coordenada de color)")

roles <- c(ID = "Identificador", REP = "Repetición / bloque",
           YEAR = "Factor temporal", CV = "Metadato",
           TRANS = "Metadato temporal", HARV = "Metadato temporal",
           IRR_M = "Predictor / tratamiento")

diccionario$Escala <- unname(escalas[diccionario$Variable])
diccionario$Rol <- unname(roles[diccionario$Variable])
diccionario$Rol[is.na(diccionario$Rol)] <- "Respuesta"
diccionario$Fuente <- basename(archivo)

print(diccionario, n = Inf, width = Inf)

# Ejemplo de escala ordinal mediante una hoja complementaria.
fenologia <- read_excel(archivo, sheet = "Phenology")
fenologia$PHENO <- factor(fenologia$PHENO,
                          levels = c("S0", "S1", "S2", "S3"),
                          ordered = TRUE)
print(table(fenologia$PHENO, useNA = "ifany"))

# Comprobacion de coherencia; no imputar ni corregir sin criterio.
diferencia <- with(datos, Y_TOT - (Y_M + Y_G + Y_ROT))
cat("Comparaciones disponibles:", sum(!is.na(diferencia)), "\n")
cat("Diferencias superiores a 0.02 q:",
    sum(abs(diferencia) > 0.02, na.rm = TRUE), "\n")

# La opcion View(diccionario) permite consultar el diccionario en RStudio.
# write.csv(diccionario, "Diccionario_Mod1_Caso1.csv", row.names = FALSE)


# BONUS TRACK | ANALISIS EXPLORATORIO DE DATOS (EDA) ----

# Código 6. Detección de valores faltantes ----

# Bonus track: nivel básico de análisis exploratorio (EDA). Un cero observado no es un faltante; no reemplazar NA automáticamente.

faltantes <- colSums(is.na(datos))
auditoria <- data.frame(
  Variable = names(datos),
  Tipo_R = vapply(datos, function(x) paste(class(x), collapse = "/"), character(1)),
  Faltantes = unname(faltantes),
  Porcentaje_NA = round(100 * faltantes / nrow(datos), 2),
  row.names = NULL
)
print(auditoria)


# Código 7. Estadística descriptiva ----

# Selecciona exclusivamente respuestas cuantitativas. La tabla reproduce el resumen de pandas con tamaños válidos, media, desviación estándar, mínimo, cuartiles y máximo.

variables <- c("Y_M", "Y_G", "Y_ROT", "Y_TOT", "FW",
               "BRIX", "pH", "T_ACID", "RED", "YELLOW")

resumen <- t(vapply(datos[variables], function(x) {
  c(n = sum(!is.na(x)),
    media = mean(x, na.rm = TRUE),
    sd = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    Q1 = quantile(x, 0.25, na.rm = TRUE, names = FALSE),
    mediana = median(x, na.rm = TRUE),
    Q3 = quantile(x, 0.75, na.rm = TRUE, names = FALSE),
    max = max(x, na.rm = TRUE))
}, numeric(8)))

print(round(resumen, 2))


# Código 8. Tabla de frecuencias ----

# Cuenta parcelas por régimen de riego; no confundir con proporción de agua aplicada.

frecuencia <- sort(table(datos$IRR_M), decreasing = TRUE)
print(frecuencia)


# Código 9. Frecuencias absolutas y relativas ----

# Calcula proporciones y porcentajes de parcelas en cada régimen.

tabla_frecuencias <- as.data.frame(frecuencia)
names(tabla_frecuencias) <- c("IRR_M", "Frecuencia")
tabla_frecuencias$Porcentaje <- round(
  100 * tabla_frecuencias$Frecuencia / sum(tabla_frecuencias$Frecuencia), 2
)
print(tabla_frecuencias)


# Código 10. Gráfico de barras ----

# EDA univariado para una variable cualitativa: distribución del número de parcelas.

p10 <- ggplot(datos, aes(x = IRR_M)) +
  geom_bar(fill = "#43849D") +
  labs(title = "Frecuencia de los tratamientos de riego",
       x = "Régimen de riego", y = "Frecuencia") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p10)


# Código 11. Gráfico circular ----

# Representa la composición porcentual de las parcelas. Las categorías no son porcentajes comparables de agua aplicada.

p11 <- ggplot(tabla_frecuencias,
              aes(x = "", y = Frecuencia, fill = IRR_M)) +
  geom_col(width = 1, color = "white") +
  geom_text(aes(label = paste0(Porcentaje, "%")),
            position = position_stack(vjust = 0.5), size = 3.8) +
  coord_polar(theta = "y") +
  scale_fill_manual(values = colores_riego) +
  labs(title = "Distribución porcentual de las parcelas",
       fill = "Régimen de riego") +
  theme_void(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(p11)


# Código 12. Histograma ----

# Explora la forma y dispersión de la producción comercial.

p12 <- ggplot(datos, aes(x = Y_M)) +
  geom_histogram(bins = 10, fill = "#429A84", color = "white", na.rm = TRUE) +
  labs(title = "Distribución de la producción comercial",
       x = "Producción comercial (q)", y = "Frecuencia")

print(p12)


# Código 13. Gráfico de densidad ----

# Visualiza una estimación suavizada de la distribución. La altura representa densidad, no frecuencia absoluta.

p13 <- ggplot(datos, aes(x = Y_M)) +
  geom_density(fill = "#5B94C3", color = "#386FA0", alpha = 0.55,
               trim = TRUE, na.rm = TRUE) +
  labs(title = "Densidad de la producción comercial",
       x = "Producción comercial (q)", y = "Densidad")

print(p13)


# Código 14. Histograma con curva de densidad ----

# El histograma se escala en densidad para poder superponer la curva.

p14 <- ggplot(datos, aes(x = Y_M)) +
  geom_histogram(aes(y = after_stat(density)), bins = 10,
                 fill = "#5CADA1", color = "white", na.rm = TRUE) +
  geom_density(color = "#234D58", linewidth = 1, trim = TRUE, na.rm = TRUE) +
  labs(title = "Histograma y densidad",
       x = "Producción comercial (q)", y = "Densidad")

print(p14)


# Código 15. Diagrama de caja y bigotes (Boxplot) ----

# Identifica mediana, cuartiles, dispersión central y observaciones potencialmente atípicas. No elimina automáticamente valores extremos.

p15 <- ggplot(datos, aes(x = Y_M, y = "")) +
  geom_boxplot(fill = "#E5A65F", color = "#8B5C32", na.rm = TRUE) +
  labs(title = "Boxplot de la producción comercial",
       x = "Producción comercial (q)", y = NULL) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())

print(p15)


# Código 16. Boxplot por tratamiento de riego ----

# EDA bivariado: compara una respuesta cuantitativa entre categorías nominales.

p16 <- ggplot(datos, aes(x = IRR_M, y = Y_M, fill = IRR_M)) +
  geom_boxplot(na.rm = TRUE, show.legend = FALSE) +
  scale_fill_manual(values = colores_riego) +
  labs(title = "Producción comercial por régimen de riego",
       x = "Régimen de riego", y = "Producción comercial (q)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p16)


# Código 17. Gráfico de violín ----

# Combina densidad y caja por régimen. Los grupos con pocos registros requieren interpretación prudente.

p17 <- ggplot(datos, aes(x = IRR_M, y = Y_M, fill = IRR_M)) +
  geom_violin(trim = TRUE, alpha = 0.7, na.rm = TRUE, show.legend = FALSE) +
  geom_boxplot(width = 0.13, fill = "white", outlier.shape = NA, na.rm = TRUE) +
  scale_fill_manual(values = colores_riego) +
  labs(title = "Distribución de la producción por régimen",
       x = "Régimen de riego", y = "Producción comercial (q)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p17)


# Código 18. Gráfico de pirámide comparativa ----

# Compara la cantidad de parcelas con riego al 100% frente a otros regímenes por campaña; no representa el efecto del riego sobre la producción.

tabla_piramide <- as.data.frame(table(
  Campana = factor(datos$YEAR, levels = sort(unique(datos$YEAR))),
  Grupo = factor(ifelse(datos$IRR_M == "100%", "Riego 100%", "Otros regimenes"),
                 levels = c("Riego 100%", "Otros regimenes"))
))
names(tabla_piramide) <- c("Campana", "Grupo", "Frecuencia")
tabla_piramide$Valor <- ifelse(tabla_piramide$Grupo == "Riego 100%",
                                -tabla_piramide$Frecuencia,
                                tabla_piramide$Frecuencia)
print(tabla_piramide)

limite <- max(abs(tabla_piramide$Valor)) + 1
p18 <- ggplot(tabla_piramide, aes(x = Valor, y = Campana, fill = Grupo)) +
  geom_col(position = "identity", width = 0.75) +
  geom_vline(xintercept = 0, color = "grey25") +
  scale_x_continuous(limits = c(-limite, limite), labels = abs) +
  scale_fill_manual(values = c("Riego 100%" = "#4C78A8",
                              "Otros regimenes" = "#F2A65A")) +
  labs(title = "Distribución de parcelas por campaña",
       x = "Número de parcelas", y = "Campaña agrícola", fill = NULL) +
  theme(legend.position = "bottom")

print(p18)


# Código 19. Diagrama de dispersión (Scatter plot) ----

# Explora la asociación entre producción comercial y calidad (°Bx), diferenciando los regímenes. No implica causalidad.

p19 <- ggplot(datos, aes(x = Y_M, y = BRIX, color = IRR_M)) +
  geom_point(size = 2.7, alpha = 0.85, na.rm = TRUE) +
  scale_color_manual(values = colores_riego) +
  labs(title = "Producción comercial y sólidos solubles",
       x = "Producción comercial (q)", y = "Sólidos solubles (°Bx)",
       color = "Régimen") +
  theme(legend.position = "bottom")

print(p19)


# Código 20. Matriz de diagramas de dispersión (Pairplot) ----

# Introducción a la lógica multivariada. GGally permite reproducir el pairplot de Python. Si no está instalado, el código utiliza pairs de R base como alternativa. En la matriz se excluyen identificadores y se emplean respuestas cuantitativas.

seleccion <- c("Y_M", "FW", "BRIX", "pH")

if (requireNamespace("GGally", quietly = TRUE)) {
  p20 <- GGally::ggpairs(
    data = datos,
    columns = match(seleccion, names(datos)),
    mapping = aes(color = IRR_M),
    upper = list(continuous = "blank"),
    lower = list(continuous = "points"),
    diag = list(continuous = "barDiag"),
    progress = FALSE
  )
  print(p20)
} else {
  print(data.frame(Regimen = names(colores_riego),
                   Color = unname(colores_riego)))
  pairs(as.data.frame(datos[seleccion]), upper.panel = NULL,
        pch = 19, col = unname(colores_riego[as.character(datos$IRR_M)]),
        main = "Matriz de diagramas de dispersión")
}


# Código 21. Matriz de correlaciones ----

# Pearson usa pares disponibles para conservar observaciones parcialmente completas. Se excluyen los códigos ID, REP, el año y Y_TOT para evitar redundancia directa con sus componentes. Los tamaños por pareja pueden variar.

variables_cor <- c("Y_M", "Y_G", "Y_ROT", "FW", "BRIX", "pH",
                   "T_ACID", "RED", "YELLOW")

correlacion <- cor(datos[variables_cor],
                   use = "pairwise.complete.obs", method = "pearson")
print(round(correlacion, 3))

validos <- !is.na(as.matrix(datos[variables_cor]))
n_pares <- crossprod(1L * validos)
print(n_pares)


# Código 22. Mapa de calor (Heatmap) ----

# Representa intensidad y signo de las correlaciones. Ninguna correlación, por sí misma, demuestra causalidad.

library(corrplot)

corrplot(
  correlacion,
  method = "color",
  type = "full",
  col = colorRampPalette(
    c("#2166AC", "white", "#B2182B")
  )(200),
  addCoef.col = "black",
  number.cex = 0.8,
  tl.col = "black",
  tl.srt = 45,
  diag = TRUE,
  title = "Correlaciones de variables hortícolas",
  mar = c(0, 0, 2, 0)
)

# Cierre formativo: variabilidad y pregunta multivariada ----

# Resumen descriptivo por campaña agrícola. Las campañas, tratamientos y repeticiones condicionan la comparación. Las tres hojas principales no proporcionan coordenadas de parcelas, conteos de insectos ni incidencia/severidad de enfermedades; no atribuir variabilidad a la heterogeneidad espacial o enfermedad sin evidencia. Las variables edáficas, climáticas y fenológicas se encuentran en hojas complementarias. Pregunta defendible: ¿cómo se relaciona el régimen de riego con el perfil conjunto de producción, peso del fruto y sólidos solubles, considerando las campañas y repeticiones? Buscar evidencia en Consensus (https://consensus.app/) con la pregunta: How does deficit irrigation affect yield and fruit quality in processing tomatoes? Verificar los artículos originales y relacionarlos con las variables disponibles. Este módulo no ajusta modelos inferenciales ni predictivos.

resumen_campana <- datos |>
  group_by(YEAR) |>
  summarise(n = n(), media_Y_M = mean(Y_M, na.rm = TRUE),
            media_BRIX = mean(BRIX, na.rm = TRUE), .groups = "drop")

print(resumen_campana)

# Exportaciones opcionales:
# write.csv(auditoria, "Auditoria_Mod1_Caso1.csv", row.names = FALSE)
# write.csv(datos, "Matriz_Mod1_Caso1.csv", row.names = FALSE)
# sessionInfo()
