# ==============================================================================
# GUIA DE APRENDIZAJE No. 2 - Actividad 1: Analisis Exploratorio de Datos (EDA)
# Datos: airquality (viene con R, no hay que instalar nada)
# Programa: Procesamiento de Datos para Modelos de Inteligencia Artificial - SENA
# Autor: Juan Sebastian Aley, Juan de az, Alexander Quintero 
# ------------------------------------------------------------------------------
# COMO LEER ESTE ARCHIVO
#   - Cada fase de la guia tiene su bloque. Dentro, cada PASO dice:
#       "QUE HACE"  -> explicacion del comando en palabras simples
#       "RESULTADO" -> lo que veras en la consola o en el grafico
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. PREPARACION
# ------------------------------------------------------------------------------

# QUE HACE: options() cambia como R muestra los numeros.
#   digits = 5 -> muestra 5 cifras significativas; width = 100 -> ancho de linea.
options(digits = 5, width = 100)

# QUE HACE: set.seed() fija el generador aleatorio. Solo lo usamos en la prueba
#   chi-cuadrado simulada (Fase 8) para que el resultado sea siempre el mismo.
set.seed(2026)

# QUE HACE: crea (si no existe) una carpeta para guardar los graficos como PNG
#   y poder pegarlos luego en el informe.
carpeta_fig <- "figuras_airquality"
if (!dir.exists(carpeta_fig)) dir.create(carpeta_fig)

# QUE HACE: funcion propia que recibe un nombre y una funcion que dibuja.
#   1) png() abre un archivo de imagen, 2) f() dibuja dentro de el,
#   3) dev.off() lo cierra y lo guarda, 4) f() dibuja otra vez en pantalla.
dibujar <- function(nombre, f, ancho = 1000, alto = 700) {
  png(file.path(carpeta_fig, paste0(nombre, ".png")), width = ancho, height = alto, res = 120)
  f()
  dev.off()
  f()
}

# QUE HACE: imprime un encabezado bonito en la consola para separar las fases.
#   strrep("=", 70) repite el signo "=" 70 veces; cat() imprime texto.
encabezado <- function(texto) {
  cat("\n", strrep("=", 70), "\n", texto, "\n", strrep("=", 70), "\n", sep = "")
}

# QUE HACE: carga el conjunto de datos y lo copia a un objeto propio llamado
#   'aire'. Asi el original 'airquality' nunca se modifica.
data(airquality)
aire <- airquality

# CREACION DE VARIABLES: crear Mes como FACTOR con nombres (May, Jun, Jul, Ago, Sep).
# QUE HACE: factor() convierte los numeros 5..9 en categorias con etiqueta.
#   levels = 5:9 son los valores originales; labels son los nombres nuevos.
#   El orden de 'labels' fija el orden cronologico en graficos y tablas.
aire$Mes <- factor(aire$Month, levels = 5:9,
                   labels = c("May", "Jun", "Jul", "Ago", "Sep"))

# QUE HACE: vector con los nombres de las 4 variables numericas de interes.
#   Lo usaremos muchas veces para no repetir c("Ozone", ...).
vars <- c("Ozone", "Solar.R", "Wind", "Temp")

# QUE HACE: un color fijo por mes (vector con nombres) y un color por cada fila.
#   as.character(aire$Mes) busca el color que corresponde al mes de cada dia.
colores_mes <- c(May = "#1b9e77", Jun = "#d95f02", Jul = "#7570b3",
                 Ago = "#e7298a", Sep = "#66a61e")
color_fila  <- unname(colores_mes[as.character(aire$Mes)])


# ==============================================================================
# FASE 1. CONOCER LOS DATOS
# ==============================================================================
encabezado("FASE 1. CONOCER LOS DATOS")

# --- 1(a) Inspeccion basica ---------------------------------------------------
# QUE HACE cada comando:
#   head()    -> primeras 6 filas      tail()  -> ultimas 6 filas
#   dim()     -> (numero de filas, numero de columnas)
#   str()     -> estructura: tipo de cada columna y ejemplos de valores
#   summary() -> minimo, cuartiles, media, maximo y cantidad de NA por columna
cat("\n-- Primeras filas --\n");  print(head(aire))
cat("\n-- Ultimas filas --\n");   print(tail(aire))
cat("\n-- Dimensiones (filas, columnas) --\n"); print(dim(aire))
cat("\n-- Estructura --\n");      str(aire)
cat("\n-- Resumen --\n");         print(summary(aire))

# QUE HACE: sapply() aplica class() a cada columna -> tipo de dato de cada una.
cat("\n-- Tipo de cada variable --\n")
print(sapply(aire, class))

# QUE HACE: is.na() devuelve TRUE/FALSE por celda; colSums() suma los TRUE por
#   columna, o sea, cuenta los NA de cada columna.
na_por_col <- colSums(is.na(aire))
cat("\n-- NA por columna --\n"); print(na_por_col)
cat("Columnas con NA:", paste(names(na_por_col[na_por_col > 0]), collapse = ", "), "\n")

# INTERPRETACION (1a): cada fila representa un dia de observacion de la calidad
# del aire en Nueva York durante los meses de mayo a septiembre de 1973. Ozone,
# Solar.R, Wind y Temp son variables numericas porque expresan mediciones.
# Month y Day identifican el mes y el dia del registro; Mes es la version
# categorica de Month que permite comparar los meses con nombres. En la salida
# anterior se observa que Ozone y Solar.R tienen datos faltantes; los conteos
# exactos aparecen en la tabla de NA por columna.

# --- 1(b) Pregunta guia -------------------------------------------------------
# PREGUNTA GUIA: como se relacionan la temperatura, el viento, la radiacion solar
#   y el mes con los niveles de ozono?
# JUSTIFICACION: el ozono cercano al suelo se relaciona con condiciones del clima,
# como la temperatura, la radiacion solar y el viento. Analizar estas variables
# ayuda a entender en que condiciones se presentan niveles altos de ozono. Por eso
# Ozone es la variable principal que quiero explicar, mientras las demas variables
# sirven para estudiar con cuales condiciones puede estar relacionada.


# ==============================================================================
# FASE 2. CALIDAD Y LIMPIEZA
# ==============================================================================
encabezado("FASE 2. CALIDAD Y LIMPIEZA")

# --- 2(a) Faltantes y duplicados ----------------------------------------------
# QUE HACE: cuenta NA por columna y los convierte en porcentaje del total de filas.
n_na   <- colSums(is.na(aire[, c(vars, "Month", "Day")]))
pct_na <- round(100 * n_na / nrow(aire), 2)
cat("\n-- Faltantes por columna --\n")
print(data.frame(columna = names(n_na), cantidad = as.integer(n_na),
                 porcentaje = pct_na, row.names = NULL))

# QUE HACE: complete.cases() da TRUE en las filas SIN ningun NA. El signo '!' lo
#   invierte, y sum() cuenta las filas que tienen AL MENOS un NA.
cols_base <- c(vars, "Month", "Day")
filas_con_na <- sum(!complete.cases(aire[, cols_base]))
cat("\nFilas con al menos un NA:", filas_con_na, "\n")

# QUE HACE: duplicated() marca como TRUE las filas que repiten otra fila anterior.
n_duplicadas <- sum(duplicated(aire[, cols_base]))
cat("Filas duplicadas:", n_duplicadas, "\n")

# --- 2(b) Copia limpia --------------------------------------------------------
# QUE HACE: se queda solo con las filas completas. 'aire' queda intacto (dato crudo).
aire_limpio <- aire[complete.cases(aire[, cols_base]), ]
pct_perdido <- 100 * (1 - nrow(aire_limpio) / nrow(aire))
cat("\nFilas originales:", nrow(aire), "| limpias:", nrow(aire_limpio),
    "| % perdido:", round(pct_perdido, 2), "\n")

# INTERPRETACION (2b): eliminar las filas incompletas facilita algunos calculos,
# pero no considero que sea la mejor decision para todo el analisis porque se
# pierde una parte importante de la informacion. La base limpia sirve para
# comparar variables usando los mismos dias, pero puede representar peor algunos
# meses si los faltantes no estan repartidos de manera uniforme. Para un estudio
# mas completo seria conveniente evaluar una imputacion, por ejemplo usando la
# mediana de cada mes, y comparar sus resultados con los de esta limpieza.


# ==============================================================================
# FASE 3. RESUMEN ESTADISTICO NUMERICO
# ==============================================================================
encabezado("FASE 3. RESUMEN ESTADISTICO")

# --- 3(a) Tabla de resumen ----------------------------------------------------
# QUE HACE: funcion que, dado un vector x, quita los NA y devuelve 10 estadisticos.
#   mean = media, median = mediana, sd = desviacion estandar,
#   CV% = sd/media*100 (variacion relativa), quantile = cuartiles, IQR = Q3 - Q1.
resumen <- function(x) {
  x <- x[!is.na(x)]
  c(n = length(x), media = mean(x), mediana = median(x), desv = sd(x),
    CV_pct = 100 * sd(x) / mean(x), minimo = min(x),
    Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)),
    maximo = max(x), IQR = IQR(x))
}
# QUE HACE: sapply() aplica 'resumen' a las 4 columnas; t() transpone para que
#   cada variable quede en una fila; round() redondea a 2 decimales.
tabla_resumen <- round(t(sapply(aire[, vars], resumen)), 2)
print(tabla_resumen)

# QUE HACE: which.max() da la posicion del CV mas grande -> variable que mas varia.
var_mas_variable <- rownames(tabla_resumen)[which.max(tabla_resumen[, "CV_pct"])]
cat("\nVariable con mayor variacion relativa:", var_mas_variable,
    "(CV =", tabla_resumen[var_mas_variable, "CV_pct"], "%)\n")

# INTERPRETACION (3a): el coeficiente de variacion permite comparar la dispersion
# relativa porque expresa la desviacion estandar como porcentaje de la media y no
# depende de la unidad de medida. Por eso es mas util que comparar directamente
# las desviaciones de variables medidas en ppb, langley, mph y grados Fahrenheit.
# La variable con el CV mas alto es la que presenta mayor variacion respecto a su
# propio promedio. Hay que tomar con precaucion el CV de Temp: Fahrenheit no tiene
# cero absoluto, por lo que su interpretacion relativa no es tan adecuada.

# --- 3(b) Media, moda y mediana por mes ---------------------------------------
# QUE HACE: R no trae funcion de moda; esta busca el valor que mas se repite.
#   unique() = valores distintos, match() ubica cada dato, tabulate() cuenta
#   repeticiones, which.max() toma el mas frecuente (si hay empate, el primero).
moda <- function(x) {
  x <- x[!is.na(x)]
  u <- unique(x)
  u[which.max(tabulate(match(x, u)))]
}
# QUE HACE: split() separa la variable por mes; sapply() calcula cada estadistico
#   por grupo; rbind() apila las 3 filas (media, moda, mediana) en una tabla.
por_mes <- function(variable) {
  grupos <- split(aire[[variable]], aire$Mes)
  rbind(media   = sapply(grupos, mean, na.rm = TRUE),
        moda    = sapply(grupos, moda),
        mediana = sapply(grupos, median, na.rm = TRUE))
}
tab_ozono  <- por_mes("Ozone")
tab_temp   <- por_mes("Temp")
tab_viento <- por_mes("Wind")
cat("\n-- Ozone por mes --\n");  print(round(tab_ozono, 2))
cat("\n-- Temp por mes --\n");   print(round(tab_temp, 2))
cat("\n-- Wind por mes --\n");   print(round(tab_viento, 2))

mes_calido <- names(which.max(tab_temp["media", ]))
mes_fresco <- names(which.min(tab_temp["media", ]))
cat("\nDATOS PARA TU REDACCION (3b):\n")
cat("  Mes mas calido:", mes_calido, "-> Temp", round(tab_temp["media", mes_calido], 1),
    "F, Ozone", round(tab_ozono["media", mes_calido], 1), "ppb, Wind",
    round(tab_viento["media", mes_calido], 1), "mph\n")
cat("  Mes mas fresco:", mes_fresco, "-> Temp", round(tab_temp["media", mes_fresco], 1),
    "F, Ozone", round(tab_ozono["media", mes_fresco], 1), "ppb, Wind",
    round(tab_viento["media", mes_fresco], 1), "mph\n")

# INTERPRETACION (3b): para comparar los meses, tomo como referencia sus medias.
# El mes mas calido y el mas fresco, junto con sus medias de temperatura, ozono y
# viento, se imprimen justo arriba. Si en el mes calido el ozono es mayor y el
# viento menor, los resultados son compatibles con la idea de que el calor favorece
# la formacion de ozono y el viento ayuda a dispersarlo. Esta comparacion muestra
# una asociacion, pero por si sola no demuestra que una variable cause la otra.
# La moda aporta menos informacion en estas variables numericas porque puede haber
# varios valores repetidos o empates.


# ==============================================================================
# FASE 4. ANALISIS UNIVARIADO
# ==============================================================================
encabezado("FASE 4. ANALISIS UNIVARIADO")

# QUE HACE: vector de Ozone sin NA (lo usan varios graficos).
oz <- aire$Ozone[!is.na(aire$Ozone)]

# --- 4(a) Histograma + densidad + media + mediana -----------------------------
# QUE HACE: hist(freq = FALSE) dibuja densidad en vez de conteos, para poder
#   superponer lines(density(...)). abline(v = ...) traza lineas verticales.
dibujar("f4a_hist_ozone", function() {
  hist(oz, freq = FALSE, breaks = 15, col = "lightblue", border = "white",
       main = "Distribucion de Ozone (ppb)", xlab = "Ozone (ppb)", ylab = "Densidad")
  lines(density(oz), lwd = 2, col = "darkblue")
  abline(v = mean(oz),   col = "red",       lwd = 2)
  abline(v = median(oz), col = "darkgreen", lwd = 2, lty = 2)
  legend("topright", bty = "n", lwd = 2, lty = c(1, 2, 1),
         col = c("red", "darkgreen", "darkblue"),
         legend = c(paste("Media =", round(mean(oz), 1)),
                    paste("Mediana =", round(median(oz), 1)), "Densidad"))
})
# QUE HACE: coeficiente de asimetria = promedio de (x - media)^3 / sd^3.
#   Positivo = cola larga a la derecha.
m3 <- mean((oz - mean(oz))^3)
s3 <- mean((oz - mean(oz))^2)^1.5
asimetria <- m3 / s3
cat("\nOzone: media =", round(mean(oz), 2), "| mediana =", round(median(oz), 2),
    "| asimetria =", round(asimetria, 2), "\n")
# INTERPRETACION (4a): si la media es mayor que la mediana y la asimetria calculada
# es positiva, la distribucion tiene una cola hacia los valores altos. Esto indica
# que la mayoria de los dias presenta niveles de ozono bajos o intermedios, mientras
# que unos pocos dias con concentraciones elevadas aumentan el promedio. Por eso,
# la mediana tambien es importante para describir un dia tipico.

# --- 4(b) Histogramas por mes con las MISMAS escalas --------------------------
# QUE HACE: 'cortes' fija los mismos intervalos (de 20 en 20) para todos los meses
#   y 'techo' calcula la frecuencia maxima, para que todos usen el mismo eje Y.
cortes <- seq(0, ceiling(max(oz) / 20) * 20, by = 20)
techo  <- max(sapply(split(aire$Ozone, aire$Mes),
                     function(x) max(hist(x[!is.na(x)], breaks = cortes, plot = FALSE)$counts)))
dibujar("f4b_hist_ozone_por_mes", function() {
  par(mfrow = c(2, 3))                       # panel de 2 filas x 3 columnas
  for (m in levels(aire$Mes)) {
    x <- aire$Ozone[aire$Mes == m]; x <- x[!is.na(x)]
    hist(x, breaks = cortes, xlim = c(0, max(cortes)), ylim = c(0, techo),
         col = colores_mes[m], border = "white",
         main = paste("Ozone -", m), xlab = "Ozone (ppb)", ylab = "Frecuencia")
    abline(v = median(x), lty = 2, lwd = 2)  # linea punteada = mediana del mes
  }
  par(mfrow = c(1, 1))
}, ancho = 1300, alto = 800)
cat("\nMedia - mediana de Ozone por mes (positivo = asimetria a la derecha):\n")
print(round(sapply(split(aire$Ozone, aire$Mes),
                   function(x) mean(x, na.rm = TRUE) - median(x, na.rm = TRUE)), 2))
# INTERPRETACION (4b): comparo la posicion de las medianas, el ancho de los
# histogramas y la forma de cada distribucion. Los meses cuya mediana esta mas a
# la derecha presentan niveles tipicos de ozono mas altos; los histogramas mas
# extendidos muestran mayor dispersion. Si la cola derecha se observa en varios
# meses, la asimetria tambien esta presente dentro de los grupos. Si aparece sobre
# todo al juntar los meses, parte de la forma global puede deberse a las diferencias
# estacionales entre ellos.

# --- 4(c) Barras: validos y faltantes de Ozone por mes ------------------------
# QUE HACE: tapply() aplica una operacion por grupo (mes). !is.na = dato valido.
validos  <- tapply(!is.na(aire$Ozone), aire$Mes, sum)
faltan   <- tapply(is.na(aire$Ozone),  aire$Mes, sum)
dias_mes <- as.numeric(table(aire$Mes))
pct_falt <- round(100 * faltan / dias_mes, 1)

# QUE HACE: barplot() dibuja las barras (cada mes separado); barplot devuelve las
#   posiciones X de las barras y text(..., pos = 3) escribe el valor encima.
dibujar("f4c_barras_validos_ozone", function() {
  b <- barplot(validos, col = colores_mes, ylim = c(0, max(validos) * 1.15),
               main = "Registros validos de Ozone por mes",
               xlab = "Mes", ylab = "Cantidad de registros")
  text(b, validos, labels = validos, pos = 3)
}, ancho = 900, alto = 650)
dibujar("f4c_barras_faltantes_ozone", function() {
  b <- barplot(faltan, col = colores_mes, ylim = c(0, max(faltan) * 1.2),
               main = "Faltantes (NA) de Ozone por mes",
               xlab = "Mes", ylab = "Cantidad de NA")
  text(b, faltan, labels = faltan, pos = 3)
}, ancho = 900, alto = 650)
cat("\nValidos por mes:\n");  print(validos)
cat("Faltantes por mes y % de los dias del mes:\n"); print(rbind(cantidad_NA = faltan, porcentaje = pct_falt))
# INTERPRETACION (4c): las barras muestran que el numero de registros validos no
# es igual en todos los meses. Para comparar justamente, tambien reviso el porcentaje
# de NA y no solamente su cantidad, porque cada mes tiene distinto numero de dias.
# Si los porcentajes son diferentes, algunos promedios mensuales se calculan con
# menos observaciones y pueden ser menos representativos. Por eso interpreto las
# diferencias entre meses teniendo presente el tamano de cada muestra.

# --- 4(d) Diagramas de caja ---------------------------------------------------
# (i) Global, horizontal, con fivenum() e IQR escritos.
#   fivenum() = minimo, Q1, mediana, Q3, maximo (resumen de 5 numeros).
dibujar("f4d1_caja_ozone_global", function() {
  boxplot(aire$Ozone, horizontal = TRUE, col = "lightblue",
          xlab = "Ozone (ppb)", main = "Ozone global")
  mtext(paste("fivenum:", paste(fivenum(aire$Ozone), collapse = " | "),
              "   IQR =", IQR(aire$Ozone, na.rm = TRUE)), side = 3, line = 0.2, cex = 0.8)
}, ancho = 1000, alto = 500)
cat("\nfivenum(Ozone):", fivenum(aire$Ozone), "| IQR =", IQR(aire$Ozone, na.rm = TRUE), "\n")

# (ii) Por mes: la formula 'Ozone ~ Mes' significa "Ozone segun Mes".
#   Como Mes es factor ordenado, salen en orden cronologico y 'col' da un color por mes.
dibujar("f4d2_caja_ozone_por_mes", function() {
  boxplot(Ozone ~ Mes, data = aire, col = colores_mes,
          xlab = "Mes", ylab = "Ozone (ppb)", main = "Ozone por mes")
})

# (iii) Las 4 variables estandarizadas: scale() resta la media y divide por la
#   desviacion (z-score), asi todas quedan en la misma escala y se pueden comparar.
aire_z <- as.data.frame(scale(aire[, vars]))
dibujar("f4d3_caja_estandarizadas", function() {
  boxplot(aire_z, col = c("lightblue", "khaki", "lightgreen", "salmon"),
          ylab = "Valor estandarizado (z)", main = "Variables estandarizadas con scale()")
  abline(h = 0, lty = 2)
})
# INTERPRETACION (4d): en el diagrama global observo la mediana y la longitud de
# la caja para reconocer el centro y la dispersion del ozono. En las cajas por mes
# comparo como cambia esa distribucion durante el periodo. En el grafico de variables
# estandarizadas, los valores alejados de cero indican observaciones poco habituales
# respecto al promedio de cada variable. Los puntos fuera de los bigotes pueden ser
# posibles valores atipicos, pero no necesariamente son errores.


# ==============================================================================
# FASE 5. VALORES ATIPICOS (REGLA DE TUKEY: 1.5 x IQR)
# ==============================================================================
encabezado("FASE 5. VALORES ATIPICOS")

# --- 5(a) Funcion de Tukey ----------------------------------------------------
# QUE HACE: un dato es atipico si esta por debajo de Q1 - 1.5*IQR o por encima de
#   Q3 + 1.5*IQR. La funcion ignora los NA y devuelve los valores atipicos.
atipicos <- function(x) {
  x  <- x[!is.na(x)]
  q  <- quantile(x, c(0.25, 0.75))
  lim_inf <- q[1] - 1.5 * (q[2] - q[1])
  lim_sup <- q[2] + 1.5 * (q[2] - q[1])
  x[x < lim_inf | x > lim_sup]
}
cat("\n-- Cantidad de atipicos por variable (global) --\n")
print(sapply(aire[, vars], function(x) length(atipicos(x))))
for (v in vars) cat(v, ":", atipicos(aire[[v]]), "\n")
cat("\n-- Atipicos de Ozone por mes --\n")
print(tapply(aire$Ozone, aire$Mes, function(x) length(atipicos(x))))
# NOTA: cada mes tiene su propio Q1, Q3 e IQR; un valor puede ser atipico en su
#   mes y no serlo globalmente (y al reves). boxplot() usa bisagras (fivenum), por
#   eso puede diferir ligeramente de quantile().

# --- 5(b) Visualizacion e identificacion del maximo ---------------------------
dibujar("f5b_caja_ozone_atipicos", function() {
  boxplot(Ozone ~ Mes, data = aire, col = colores_mes, outpch = 19, outcol = "red",
          xlab = "Mes", ylab = "Ozone (ppb)", main = "Ozone por mes (atipicos en rojo)")
})
# QUE HACE: which.max() da la fila del maximo; la usamos para ver ese dia completo.
fila_max <- which.max(aire$Ozone)
cat("\n-- Dia con el maximo de Ozone --\n")
print(aire[fila_max, c("Month", "Day", "Mes", "Ozone", "Solar.R", "Wind", "Temp")])

# QUE HACE: ecdf(x)(valor) dice que porcentaje de los dias tiene un valor <= al
#   de ese dia. Asi vemos si ese dia fue extremo en calor, radiacion y viento.
dia <- aire[fila_max, ]
for (v in c("Temp", "Solar.R", "Wind")) {
  cat(v, "= ", dia[[v]], " -> percentil ",
      round(100 * ecdf(aire[[v]][!is.na(aire[[v]])])(dia[[v]])), "\n", sep = "")
}
# INTERPRETACION Y DECISION (5b): el registro maximo debe revisarse junto con la
# temperatura, la radiacion solar y el viento del mismo dia. Si esas condiciones
# son coherentes con una concentracion alta de ozono y no hay evidencia de un error
# de captura, decido conservarlo. Un valor atipico no significa automaticamente
# que sea incorrecto; puede representar un episodio real que es importante estudiar.


# ==============================================================================
# FASE 6. ANALISIS BIVARIADO
# ==============================================================================
encabezado("FASE 6. ANALISIS BIVARIADO")

# --- 6(a) Dispersion Temp vs Ozone --------------------------------------------
# DECISION SOBRE NA: cor(..., use = "complete.obs") usa solo los dias con Temp Y
#   Ozone disponibles (no se inventan datos).
r_temp_oz <- cor(aire$Temp, aire$Ozone, use = "complete.obs")
ok <- complete.cases(aire$Temp, aire$Ozone)
dibujar("f6a_dispersion_temp_ozone", function() {
  plot(aire$Temp, aire$Ozone, col = color_fila, pch = 19,
       xlab = "Temp (grados F)", ylab = "Ozone (ppb)",
       main = paste("Temp vs Ozone  (r =", round(r_temp_oz, 3), ")"))
  abline(lm(Ozone ~ Temp, data = aire), lwd = 2)          # recta de tendencia (minimos cuadrados)
  lines(lowess(aire$Temp[ok], aire$Ozone[ok]), lty = 2, lwd = 2, col = "gray40")  # curva suavizada
  legend("topleft", bty = "n", legend = c(levels(aire$Mes), "Recta lineal", "Lowess"),
         col = c(colores_mes, "black", "gray40"), pch = c(rep(19, 5), NA, NA),
         lty = c(rep(NA, 5), 1, 2), lwd = c(rep(NA, 5), 2, 2))
})
cat("\nr(Temp, Ozone) =", round(r_temp_oz, 3), "con", sum(ok), "pares completos\n")
# INTERPRETACION (6a): el signo de r indica la direccion de la relacion: positivo
# significa que, en general, al aumentar la temperatura tambien aumenta el ozono;
# negativo indicaria que una variable sube mientras la otra baja. Como orientacion,
# valores de |r| menores de 0.4 indican relacion debil, entre 0.4 y 0.7 moderada,
# y mayores de 0.7 fuerte. Comparo la recta con la curva LOWESS: si la curva se
# separa de la recta, la relacion puede tener una forma no completamente lineal.
# El calculo usa solo los dias con ambas mediciones disponibles.

# --- 6(b) Matriz de dispersion y mapa de calor --------------------------------
# QUE HACE: pairs() grafica todas las combinaciones de variables en una matriz.
dibujar("f6b_matriz_dispersion", function() {
  pairs(aire[, vars], pch = 19, col = adjustcolor("steelblue", 0.6),
        main = "Matriz de dispersion")
}, ancho = 1000, alto = 900)

# DECISION SOBRE NA: "pairwise.complete.obs" usa, para cada par de variables, todos
#   los dias donde ambas existen (aprovecha mas datos). Se compara con
#   "complete.obs" (solo filas totalmente completas) para verificar que no cambia
#   la conclusion.
R_pares <- cor(aire[, vars], use = "pairwise.complete.obs")
R_comp  <- cor(aire[, vars], use = "complete.obs")
cat("\n-- Correlaciones (pairwise) --\n"); print(round(R_pares, 3))
cat("\n-- Correlaciones (complete.obs) --\n"); print(round(R_comp, 3))

# QUE HACE: mapa de calor hecho a mano con image(); escribe r en cada celda con text().
mapa_calor <- function(m, titulo_g) {
  n <- ncol(m)
  paleta <- colorRampPalette(c("firebrick", "white", "steelblue"))(100)  # rojo(-) a azul(+)
  par(mar = c(5, 6, 4, 2))
  image(1:n, 1:n, t(m[n:1, ]), col = paleta, zlim = c(-1, 1),
        axes = FALSE, xlab = "", ylab = "", main = titulo_g)
  axis(1, at = 1:n, labels = colnames(m))
  axis(2, at = 1:n, labels = rev(rownames(m)), las = 1)
  for (i in 1:n) for (j in 1:n) text(j, n - i + 1, sprintf("%.2f", m[i, j]))
  box()
}
dibujar("f6b_mapa_calor", function() mapa_calor(R_pares, "Correlaciones (r de Pearson)"),
        ancho = 900, alto = 750)

# QUE HACE: toma solo el triangulo superior (cada par una vez) y ordena por |r|.
pos <- which(upper.tri(R_pares), arr.ind = TRUE)
pares <- data.frame(var1 = rownames(R_pares)[pos[, 1]], var2 = colnames(R_pares)[pos[, 2]],
                    r = R_pares[pos])
pares <- pares[order(-abs(pares$r)), ]
cat("\n-- Pares ordenados por |r| --\n"); print(pares, row.names = FALSE)
# INTERPRETACION (6b): la tabla ordenada permite identificar los pares con mayor
# correlacion positiva y negativa. Una correlacion positiva significa que ambas
# variables tienden a aumentar juntas; una negativa indica que una tiende a bajar
# cuando la otra sube. Si Temp o Solar.R se relacionan positivamente con Ozone,
# el resultado es compatible con la formacion de ozono favorecida por calor y luz
# solar. Si Wind se relaciona negativamente, es compatible con la dispersion del
# contaminante. Son asociaciones lineales y no prueban causalidad.


# ==============================================================================
# FASE 7. ANALISIS MULTIVARIADO
# ==============================================================================
encabezado("FASE 7. ANALISIS MULTIVARIADO")

# --- 7(a) Temp, Ozone y Wind como tamano --------------------------------------
# QUE HACE: reescala Wind a un tamano de punto entre 0.6 y 3 (cex). Mas viento =
#   punto mas grande.
rango_w <- range(aire$Wind, na.rm = TRUE)
tamano  <- 0.6 + 2.4 * (aire$Wind - rango_w[1]) / diff(rango_w)
dibujar("f7a_burbujas", function() {
  plot(aire$Temp, aire$Ozone, col = color_fila, pch = 19, cex = tamano,
       xlab = "Temp (grados F)", ylab = "Ozone (ppb)",
       main = "Temp vs Ozone (tamano = Wind, color = mes)")
  legend("topleft", legend = levels(aire$Mes), col = colores_mes, pch = 19, bty = "n", title = "Mes")
  legend("bottomright", legend = c("Viento bajo", "Viento alto"), pch = 19,
         pt.cex = c(0.8, 2.6), col = "gray40", bty = "n", title = "Wind")
})
# QUE HACE: correlacion Temp-Ozone dentro de cada mes (split + sapply).
r_por_mes <- sapply(split(aire, aire$Mes),
                    function(d) cor(d$Temp, d$Ozone, use = "complete.obs"))
cat("\nr(Temp, Ozone) por mes:\n"); print(round(r_por_mes, 3))
cat("r global:", round(r_temp_oz, 3), "\n")
# INTERPRETACION (7a): en el grafico busco los puntos ubicados en la parte superior,
# que representan dias con mas ozono. Su tamano permite revisar si esos dias tuvieron
# poco o mucho viento, y el color indica el mes. Despues comparo las correlaciones
# mensuales con la global. Si el signo o la fuerza cambia entre meses, significa que
# la relacion no es igual durante todo el periodo. Al mezclar meses se pueden combinar
# condiciones estacionales distintas y obtener una correlacion global que oculte esas
# diferencias.

# --- 7(b) PCA -----------------------------------------------------------------
# QUE HACE: PCA resume las 4 variables en componentes no correlacionados.
#   scale. = TRUE estandariza antes: sin eso Solar.R (varianza enorme) dominaria
#   solo por su escala. PCA no admite NA, por eso usamos solo filas completas.
completas <- complete.cases(aire[, vars])
pca <- prcomp(aire[completas, vars], scale. = TRUE)
var_exp <- pca$sdev^2 / sum(pca$sdev^2)       # proporcion de varianza por componente
cat("\n-- Varianza explicada --\n")
print(data.frame(PC = paste0("PC", seq_along(var_exp)), varianza = round(var_exp, 3),
                 acumulada = round(cumsum(var_exp), 3)), row.names = FALSE)
cat("\n-- Cargas (loadings) --\n"); print(round(pca$rotation, 3))
dibujar("f7b_pca", function() {
  plot(pca$x[, 1], pca$x[, 2], col = color_fila[completas], pch = 19,
       xlab = paste0("PC1 (", round(100 * var_exp[1], 1), "%)"),
       ylab = paste0("PC2 (", round(100 * var_exp[2], 1), "%)"),
       main = "PCA: PC1 vs PC2 por mes")
  abline(h = 0, v = 0, lty = 3)
  legend("topright", legend = levels(aire$Mes), col = colores_mes, pch = 19, bty = "n")
})
# INTERPRETACION (7b): sumo los porcentajes de varianza de PC1 y PC2 para saber
# cuanta informacion resumen los dos primeros componentes. Las cargas muestran que
# variables aportan mas a cada componente. Si las cargas de PC1 tienen magnitudes
# parecidas y el mismo signo, PC1 puede interpretarse como un indicador general de
# condiciones altas o bajas en las variables. En el grafico reviso si los meses se
# agrupan o se mezclan; una separacion clara indicaria diferencias en sus perfiles,
# mientras que una mezcla indicaria que no se distinguen facilmente con estos dos ejes.


# ==============================================================================
# FASE 8. SENSIBILIDAD (EFECTO DE LOS FALTANTES)
# ==============================================================================
encabezado("FASE 8. SENSIBILIDAD")

# --- 8(a) Promedios: original (na.rm) vs limpia --------------------------------
m_orig   <- sapply(aire[, vars], mean, na.rm = TRUE)
m_limpia <- sapply(aire_limpio[, vars], mean)
tab8 <- data.frame(variable = vars, original = round(m_orig, 2), limpia = round(m_limpia, 2),
                   dif_pct = round((m_limpia - m_orig) / m_orig * 100, 2), row.names = NULL)
print(tab8)
mas_cambia <- tab8$variable[which.max(abs(tab8$dif_pct))]
cat("\nVariable que mas cambia:", mas_cambia, "(", tab8$dif_pct[tab8$variable == mas_cambia], "%)\n")
# INTERPRETACION (8a): comparo los promedios originales con los de la base limpia.
# Si las diferencias porcentuales son pequenas, las conclusiones generales parecen
# mantenerse; si una variable cambia bastante, la eliminacion de filas si influye
# en su promedio. La variable que mas cambia aparece impresa arriba. Esto puede pasar
# porque al eliminar una fila se pierden simultaneamente las demas mediciones de ese
# dia y porque los faltantes pueden concentrarse en ciertos meses.

# --- 8(b) Reparto de los faltantes de Ozone por mes ---------------------------
# QUE HACE: table() cruza Mes con "Falta/Valido"; prop.table(.., 1) da proporciones
#   por fila; chisq.test() contrasta si el reparto es parejo (p simulado porque hay
#   frecuencias pequenas).
tab_na <- table(Mes = aire$Mes, Ozone = ifelse(is.na(aire$Ozone), "Falta", "Valido"))
print(tab_na)
print(round(prop.table(tab_na, 1), 3))
prueba <- chisq.test(tab_na, simulate.p.value = TRUE, B = 10000)
cat("\nchi-cuadrado (p simulado) =", round(prueba$p.value, 4), "\n")
# INTERPRETACION (8b): comparo los porcentajes de faltantes de cada mes en la tabla.
# Si la prueba entrega un valor p menor que 0.05, hay evidencia de que la presencia
# de NA esta asociada al mes y no se distribuye de manera uniforme. Si p es igual o
# mayor que 0.05, no hay evidencia suficiente para afirmar que el reparto cambia
# entre meses; esto no demuestra que los faltantes sean completamente aleatorios.


# ==============================================================================
# FASE 9. CONCLUSIONES
# ==============================================================================
encabezado("FASE 9. CONCLUSIONES (cifras calculadas arriba)")

# QUE HACE: junta en pantalla las cifras clave. Con ellas redacta tus conclusiones.
cat("\n1) Ozone: media", round(mean(oz), 1), "| mediana", round(median(oz), 1),
    "| asimetria", round(asimetria, 2), "\n")
cat("2) Estacionalidad: mes mas calido", mes_calido, "(ozono medio",
    round(tab_ozono["media", mes_calido], 1), ") vs mas fresco", mes_fresco, "(",
    round(tab_ozono["media", mes_fresco], 1), ")\n")
cat("3) Relaciones con Ozone: Temp", round(R_pares["Temp", "Ozone"], 2),
    "| Wind", round(R_pares["Wind", "Ozone"], 2),
    "| Solar.R", round(R_pares["Solar.R", "Ozone"], 2), "\n")
cat("4) Atipicos de Ozone (global):", length(atipicos(aire$Ozone)),
    "| maximo", max(oz), "ppb\n")
cat("5) Limpieza: se perdio", round(pct_perdido, 1), "% de filas; mayor cambio en",
    mas_cambia, "(", tab8$dif_pct[tab8$variable == mas_cambia], "%)\n")

# CONCLUSIONES (maximo 3):
# 1. El ozono presenta una distribucion con valores centrales descritos por la
#    media y la mediana impresas arriba. Si la media supera la mediana, los pocos
#    dias con concentraciones altas elevan el promedio y producen asimetria positiva.
# 2. Existe un comportamiento estacional: los promedios mensuales de temperatura,
#    ozono y viento permiten comparar los meses mas calidos y frescos. Las
#    correlaciones ayudan a describir la relacion del ozono con temperatura,
#    radiacion y viento, aunque no permiten afirmar causalidad.
# 3. Los valores atipicos se deben revisar antes de eliminarlos y la limpieza
#    reduce la cantidad de observaciones. Las diferencias entre la base original
#    y la limpia, junto con la distribucion mensual de los NA, muestran cuanto
#    pueden cambiar los resultados. Como limitacion, hay datos faltantes y solo
#    se estudian cinco meses de un unico ano y lugar; por eso no se deben
#    generalizar los resultados a cualquier ciudad o periodo.


cat("\nFIN. Figuras guardadas en:", normalizePath(carpeta_fig), "\n")