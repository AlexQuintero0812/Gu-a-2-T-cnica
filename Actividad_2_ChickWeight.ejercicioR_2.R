# ==============================================================================
# GUIA DE APRENDIZAJE No. 2 - Actividad 2: Analisis Exploratorio de Datos (EDA)
# Datos: ChickWeight (viene con R, no hay que instalar nada)
# Programa: Procesamiento de Datos para Modelos de Inteligencia Artificial - SENA
# Autor: Juan Sebastian Aley, Juan de az, Alexander Quintero 
# ------------------------------------------------------------------------------
# COMO LEER ESTE ARCHIVO
#   - Cada fase de la guia tiene su bloque. Dentro, cada PASO dice "QUE HACE"
#     (explicacion del comando en palabras simples).
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. PREPARACION
# ------------------------------------------------------------------------------

# QUE HACE: options() cambia como R muestra los numeros (5 cifras, ancho 100).
options(digits = 5, width = 100)

# QUE HACE: crea (si no existe) la carpeta donde se guardan los graficos PNG.
carpeta_fig <- "figuras_chickweight"
if (!dir.exists(carpeta_fig)) dir.create(carpeta_fig)

# QUE HACE: funcion propia: guarda el grafico como PNG (png -> f() -> dev.off)
#   y luego lo dibuja otra vez en pantalla.
dibujar <- function(nombre, f, ancho = 1000, alto = 700) {
  png(file.path(carpeta_fig, paste0(nombre, ".png")), width = ancho, height = alto, res = 120)
  f()
  dev.off()
  f()
}

# QUE HACE: imprime un encabezado para separar las fases en la consola.
encabezado <- function(texto) {
  cat("\n", strrep("=", 70), "\n", texto, "\n", strrep("=", 70), "\n", sep = "")
}

# QUE HACE: carga ChickWeight y la copia a 'pollitos' como data.frame normal
#   (as.data.frame quita la clase especial "groupedData" que trae el original).
data(ChickWeight)
pollitos <- as.data.frame(ChickWeight)

# QUE HACE: Chick viene como factor "ordenado" con un orden raro de niveles.
#   Lo reconstruimos con los IDs 1..50 en orden natural. Diet ya es factor 1..4.
pollitos$Chick <- factor(as.character(pollitos$Chick), levels = as.character(1:50))
pollitos$Diet  <- factor(pollitos$Diet)

# QUE HACE: un color fijo por dieta, y los dias distintos del experimento.
colores_dieta <- c("1" = "#1b9e77", "2" = "#d95f02", "3" = "#7570b3", "4" = "#e7298a")
dias_exp <- sort(unique(pollitos$Time))      # 0, 2, 4, ..., 20, 21

# QUE HACE: funcion de resumen de 10 estadisticos (se usa en la Fase 3).
resumen <- function(x) {
  x <- x[!is.na(x)]
  c(n = length(x), media = mean(x), mediana = median(x), desv = sd(x),
    CV_pct = 100 * sd(x) / mean(x), minimo = min(x),
    Q1 = unname(quantile(x, 0.25)), Q3 = unname(quantile(x, 0.75)),
    maximo = max(x), IQR = IQR(x))
}

# QUE HACE: peso de cada pollito en un dia dado, como vector con nombre = ID.
#   Sirve para armar tablas "anchas" (una fila por pollito) sin usar merge().
peso_en_dia <- function(base, dia) {
  s <- base[base$Time == dia, ]
  setNames(s$weight, as.character(s$Chick))
}


# ==============================================================================
# FASE 1. CONOCER LOS DATOS
# ==============================================================================
encabezado("FASE 1. CONOCER LOS DATOS")

# --- 1(a) Inspeccion basica ---------------------------------------------------
# QUE HACE: head/tail = primeras/ultimas filas; dim = (filas, columnas);
#   str = estructura y tipo de cada columna; summary = resumen estadistico.
cat("\n-- Primeras filas --\n");  print(head(pollitos))
cat("\n-- Ultimas filas --\n");   print(tail(pollitos))
cat("\n-- Dimensiones --\n");     print(dim(pollitos))
cat("\n-- Estructura --\n");      str(pollitos)
cat("\n-- Resumen --\n");         print(summary(pollitos))
cat("\n-- Tipo de cada variable --\n"); print(sapply(pollitos, class))

# QUE HACE: pollitos por dieta AL INICIO = filas del dia 0 contadas por dieta.
inicio_dieta <- table(pollitos$Diet[pollitos$Time == 0])
cat("\n-- Pollitos por dieta al inicio (dia 0) --\n"); print(inicio_dieta)

# INTERPRETACION (1a): cada fila representa una medicion del peso, en gramos, de
# un pollito en un dia especifico del experimento. Por eso un mismo pollito aparece
# en varias filas. Chick identifica al animal y Diet indica el grupo al que pertenece;
# ambas son variables categoricas. Time es numerica y representa el dia de medicion,
# mientras que weight es numerica y representa el peso. La tabla anterior muestra
# cuantos pollitos comenzaron en cada dieta.

# --- 1(b) Pregunta guia -------------------------------------------------------
# PREGUNTA: que dieta genera mayor crecimiento al dia 21 y que tan homogeneos son
#   los resultados dentro de cada grupo?
# JUSTIFICACION: comparar los pesos al dia 21 permite observar que dieta termina
# con pollitos mas pesados. Tambien reviso la dispersion, porque un promedio alto
# no significa necesariamente que todos los animales hayan crecido de forma similar.
# Asi puedo comparar tanto el resultado promedio como la variacion dentro de cada grupo.


# ==============================================================================
# FASE 2. CALIDAD Y LIMPIEZA (REGISTROS INCOMPLETOS O DESERCION)
# ==============================================================================
encabezado("FASE 2. CALIDAD Y LIMPIEZA")

# --- 2(a) Faltantes y duplicados ----------------------------------------------
# QUE HACE: colSums(is.na()) cuenta NA por columna; duplicated() marca filas repetidas.
cat("\n-- NA por columna --\n"); print(colSums(is.na(pollitos)))
cat("Filas duplicadas:", sum(duplicated(pollitos)), "\n")

# --- 2(b) Pollitos completos, pl y d21 ----------------------------------------
# QUE HACE: table() cuenta cuantas filas (mediciones) tiene cada pollito.
mediciones <- table(pollitos$Chick)
ids_completos   <- names(mediciones)[mediciones == 12]
ids_incompletos <- names(mediciones)[mediciones < 12]
cat("\nPollitos totales:", length(mediciones), "| completos:", length(ids_completos),
    "| incompletos:", length(ids_incompletos), "\n")
cat("IDs incompletos:", ids_incompletos, "\n")
cat("Mediciones de los incompletos:\n"); print(mediciones[ids_incompletos])

# QUE HACE: %in% pregunta "esta este ID dentro de la lista?"; asi filtramos pl.
pl  <- pollitos[pollitos$Chick %in% ids_completos, ]
d21 <- pollitos[pollitos$Time == 21, ]
cat("\nFilas de pl:", nrow(pl), "| filas de d21:", nrow(d21), "\n")

# QUE HACE: setequal() compara dos conjuntos sin importar el orden.
cat("Los pollitos de d21 son los mismos de pl?:",
    setequal(as.character(d21$Chick), ids_completos), "\n")

# QUE HACE: construye por_pollito (una fila por pollito completo).
por_pollito <- data.frame(Chick = ids_completos,
                          Diet  = pl$Diet[match(ids_completos, as.character(pl$Chick))])
por_pollito$peso_d0  <- unname(peso_en_dia(pl, 0)[ids_completos])
por_pollito$peso_d10 <- unname(peso_en_dia(pl, 10)[ids_completos])
por_pollito$peso_d21 <- unname(peso_en_dia(pl, 21)[ids_completos])
por_pollito$ganancia_total <- por_pollito$peso_d21 - por_pollito$peso_d0
cat("\n-- por_pollito (primeras filas) --\n"); print(head(por_pollito))

# --- 2(c) Porcentaje excluido y patron ----------------------------------------
pct_filas    <- 100 * (1 - nrow(pl) / nrow(pollitos))
pct_pollitos <- 100 * length(ids_incompletos) / length(mediciones)
cat("\nExcluido al crear pl:", round(pct_filas, 2), "% de las FILAS (",
    nrow(pollitos) - nrow(pl), "de", nrow(pollitos), ") y",
    round(pct_pollitos, 2), "% de los POLLITOS (", length(ids_incompletos), "de 50)\n")
excl_dieta <- table(pollitos$Diet[match(ids_incompletos, as.character(pollitos$Chick))])
cat("Excluidos por dieta:\n"); print(excl_dieta)
cat("% de desercion por dieta (excluidos / iniciales):\n"); print(round(100 * excl_dieta / inicio_dieta, 1))
# INTERPRETACION (2c): la tabla de excluidos por dieta permite ver si la perdida de
# pollitos fue similar entre los grupos o si se concentro en alguna dieta. Si una
# dieta tiene un porcentaje de exclusion claramente mayor, la desercion podria no
# ser aleatoria. Tambien es importante comparar el ultimo peso de los excluidos con
# el promedio de su dieta a esa edad, porque si eran mas livianos, eliminarlos puede
# elevar artificialmente el promedio de los animales que completaron el estudio.


# ==============================================================================
# FASE 3. RESUMEN ESTADISTICO NUMERICO
# ==============================================================================
encabezado("FASE 3. RESUMEN ESTADISTICO")

# --- 3(a) weight en pl; Time solo valores distintos ---------------------------
# QUE HACE: aplica 'resumen' a weight de pl; t(as.matrix()) lo deja en una fila.
cat("\n-- Resumen de weight (pl) --\n")
print(round(t(as.matrix(resumen(pl$weight))), 2))
cat("Valores distintos de Time:", dias_exp, "\n")
# EXPLICACION (3a): no calculo la media ni el CV de Time porque no es una medida
# biologica del pollito, sino el calendario establecido para tomar los pesos. Su
# funcion es indicar cuando se realizo cada medicion. En cambio, weight si es una
# medicion cuantitativa y tiene sentido resumir su centro y dispersion.

# --- 3(b) d21 por dieta; control vs suplementadas ------------------------------
# QUE HACE: split() separa weight por dieta; sapply aplica el resumen a cada grupo.
grupos21 <- split(d21$weight, d21$Diet)
tab3b <- round(t(sapply(grupos21, function(x) resumen(x)[c("n", "media", "mediana", "desv", "CV_pct")])), 2)
print(tab3b)

# QUE HACE: diferencia de cada dieta (2,3,4) frente a la dieta 1, en gramos y en %.
dif_g   <- tab3b[-1, "media"] - tab3b["1", "media"]
dif_pct <- 100 * dif_g / tab3b["1", "media"]
cat("\n-- Diferencia frente a la dieta 1 (control) --\n")
print(data.frame(dieta = rownames(tab3b)[-1], dif_gramos = round(dif_g, 2),
                 dif_porcentaje = round(dif_pct, 2), row.names = NULL))


# ==============================================================================
# FASE 4. ANALISIS UNIVARIADO
# ==============================================================================
encabezado("FASE 4. ANALISIS UNIVARIADO")

# --- 4(a) Histograma de weight en pl ------------------------------------------
dibujar("f4a_hist_weight_pl", function() {
  hist(pl$weight, freq = FALSE, breaks = 18, col = "lightblue", border = "white",
       main = "Distribucion de weight (pl)", xlab = "Peso (g)", ylab = "Densidad")
  lines(density(pl$weight), lwd = 2, col = "darkblue")
  abline(v = mean(pl$weight),   col = "red",       lwd = 2)
  abline(v = median(pl$weight), col = "darkgreen", lwd = 2, lty = 2)
  legend("topright", bty = "n", lwd = 2, lty = c(1, 2, 1), col = c("red", "darkgreen", "darkblue"),
         legend = c(paste("Media =", round(mean(pl$weight), 1)),
                    paste("Mediana =", round(median(pl$weight), 1)), "Densidad"))
})
# QUE HACE: coeficiente de asimetria (positivo = cola larga a la derecha).
asim <- mean((pl$weight - mean(pl$weight))^3) / mean((pl$weight - mean(pl$weight))^2)^1.5
cat("\nweight (pl): media =", round(mean(pl$weight), 2), "| mediana =",
    round(median(pl$weight), 2), "| asimetria =", round(asim, 2), "\n")
# INTERPRETACION (4a): comparo la media, la mediana y la forma del histograma. Al
# reunir todas las edades, se mezclan pesos de pollitos recien nacidos con pesos de
# pollitos de 21 dias. Por eso puede aparecer una distribucion amplia o asimetrica:
# no significa necesariamente que los pesos de una misma edad sigan esa forma, sino
# que el peso cambia durante el crecimiento.

# --- 4(b) Histogramas d21 por dieta + barras inicio vs completos --------------
# QUE HACE: mismos cortes (de 50 g) y mismo tope del eje Y en los 4 histogramas.
cortes <- seq(50, 400, by = 50)
techo  <- max(sapply(grupos21, function(x) max(hist(x, breaks = cortes, plot = FALSE)$counts)))
dibujar("f4b1_hist_d21_por_dieta", function() {
  par(mfrow = c(2, 2))
  for (d in levels(d21$Diet)) {
    x <- d21$weight[d21$Diet == d]
    hist(x, breaks = cortes, xlim = c(50, 400), ylim = c(0, techo), col = colores_dieta[d],
         border = "white", main = paste("Peso dia 21 - Dieta", d), xlab = "Peso (g)", ylab = "Frecuencia")
    abline(v = median(x), lty = 2, lwd = 2)
  }
  par(mfrow = c(1, 1))
})

# QUE HACE: barras agrupadas (beside = TRUE): para cada dieta, inicio vs completos.
completos_dieta <- table(d21$Diet)
mat_barras <- rbind(Inicio = inicio_dieta, Completos = completos_dieta)
print(mat_barras)
dibujar("f4b2_barras_inicio_completos", function() {
  b <- barplot(mat_barras, beside = TRUE, col = c("gray70", "steelblue"),
               ylim = c(0, max(mat_barras) + 4), main = "Pollitos al inicio vs completos por dieta",
               xlab = "Dieta", ylab = "Cantidad de pollitos")
  text(b, mat_barras, labels = mat_barras, pos = 3)
  legend("topright", legend = c("Inicio (dia 0)", "Completos (dia 21)"),
         fill = c("gray70", "steelblue"), bty = "n")
})
# INTERPRETACION (4b): comparo las medianas y la ubicacion de los histogramas para
# identificar que dietas tienen pesos finales mas altos. El ancho de cada histograma
# permite observar la dispersion: una distribucion mas extendida indica que los
# pesos de los pollitos son menos parecidos entre si. Como las escalas son iguales,
# las diferencias entre dietas se pueden comparar directamente.

# --- 4(c) Q-Q, CV por dia y cajas por dia -------------------------------------
# QUE HACE: qqnorm compara los datos con una normal; si los puntos siguen la
#   linea de qqline(), la normalidad es razonable.
dibujar("f4c1_qq_d21", function() {
  qqnorm(d21$weight, pch = 19, col = colores_dieta[as.character(d21$Diet)],
         main = "Q-Q de weight al dia 21", xlab = "Cuantiles teoricos", ylab = "Cuantiles muestrales (g)")
  qqline(d21$weight, lwd = 2)
  legend("topleft", legend = paste("Dieta", 1:4), col = colores_dieta, pch = 19, bty = "n")
})
# INTERPRETACION (4c-1): el grafico Q-Q permite revisar visualmente si los pesos
# del dia 21 se aproximan a una distribucion normal. Sin embargo, hay pocos pollitos
# por dieta, por lo que cada observacion influye bastante y el grafico tiene poca
# capacidad para mostrar desviaciones pequeñas. Tomo el resultado como una orientacion,
# no como una confirmacion definitiva de normalidad.

# QUE HACE: CV% (desv/media*100) del peso en pl para los dias 0, 10 y 21.
cv_dias <- t(sapply(c(0, 10, 21), function(t) {
  x <- pl$weight[pl$Time == t]
  c(dia = t, media = mean(x), desv = sd(x), CV_pct = 100 * sd(x) / mean(x))
}))
cat("\n-- Dispersion por dia (pl) --\n"); print(round(cv_dias, 2))

dibujar("f4c2_cajas_weight_por_dia", function() {
  boxplot(weight ~ Time, data = pl, col = "lightblue", main = "weight por dia (pl)",
          xlab = "Dia (Time)", ylab = "Peso (g)")
})
# INTERPRETACION (4c-2): a medida que los pollitos crecen, las diferencias de peso
# entre individuos pueden aumentar en gramos, por eso suele crecer la desviacion
# estandar. El CV expresa esa dispersion en relacion con el promedio: puede bajar
# si el peso medio crece mas rapido que la desviacion, o subir si las diferencias
# entre pollitos aumentan proporcionalmente. La tabla de dias 0, 10 y 21 permite
# revisar cual de esos comportamientos ocurre en estos datos.


# ==============================================================================
# FASE 5. VALORES ATIPICOS (REGLA DE TUKEY: 1.5 x IQR) - sobre d21
# ==============================================================================
encabezado("FASE 5. VALORES ATIPICOS")

# --- 5(a) Funcion de Tukey ----------------------------------------------------
# QUE HACE: devuelve las POSICIONES de los atipicos (no solo los valores), asi
#   luego podemos saber a que pollito corresponden.
pos_atipicos <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  which(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
}
g <- pos_atipicos(d21$weight)
cat("\nAtipicos globales en d21:", length(g), "\n")
if (length(g) > 0) print(d21[g, c("Chick", "Diet", "weight")])
cat("\nAtipicos por dieta en d21:\n")
for (d in levels(d21$Diet)) {
  sub <- d21[d21$Diet == d, ]
  p <- pos_atipicos(sub$weight)
  cat("Dieta", d, ":", length(p), "atipicos",
      if (length(p) > 0) paste0("-> pollito ", sub$Chick[p], " (", sub$weight[p], " g)") else "", "\n")
}

# --- 5(b) Cajas por dieta y analisis ------------------------------------------
dibujar("f5b_cajas_d21_dieta", function() {
  boxplot(weight ~ Diet, data = d21, col = colores_dieta, outpch = 19, outcol = "red",
          main = "Peso al dia 21 por dieta", xlab = "Dieta", ylab = "Peso (g)")
})
# QUE HACE: para analizar sin atipicos formales, miramos los pesos mas bajo/alto.
cat("\nPollito mas liviano y mas pesado en d21:\n")
print(d21[c(which.min(d21$weight), which.max(d21$weight)), c("Chick", "Diet", "weight")])
# INTERPRETACION (5b): los puntos extremos pueden representar pollitos que crecieron
# mas rapido o mas lento que los demas. No los considero errores solo por aparecer
# fuera de los bigotes; para eliminarlos haria falta evidencia de un problema de
# medicion o captura. La regla de Tukey tiene limitaciones en grupos pequenos porque
# los cuartiles dependen de pocas observaciones y los limites pueden cambiar mucho
# con solo uno o dos pollitos.


# ==============================================================================
# FASE 6. ANALISIS BIVARIADO
# ==============================================================================
encabezado("FASE 6. ANALISIS BIVARIADO")

# --- 6(a) Time vs weight en pl ------------------------------------------------
r_tw <- cor(pl$Time, pl$weight)
dibujar("f6a_dispersion_time_weight", function() {
  plot(pl$Time, pl$weight, col = colores_dieta[as.character(pl$Diet)], pch = 19,
       xlab = "Dia (Time)", ylab = "Peso (g)", main = paste("Time vs weight (r =", round(r_tw, 4), ")"))
  abline(lm(weight ~ Time, data = pl), lwd = 2)
  legend("topleft", legend = paste("Dieta", 1:4), col = colores_dieta, pch = 19, bty = "n")
})
cat("\nr(Time, weight) en pl =", round(r_tw, 4), "\n")
# INTERPRETACION (6a): la correlacion entre Time y weight debe ser positiva porque
# el peso generalmente aumenta conforme avanzan los dias. El valor de r resume la
# fuerza de esa tendencia lineal en el conjunto. Sin embargo, cada pollito aporta
# varias mediciones y estas no son independientes entre si. Ademas, el crecimiento
# puede no ser una linea recta. Por eso interpreto r de forma descriptiva y no como
# una prueba estadistica independiente.

# --- 6(b) Matriz y mapa de calor en por_pollito -------------------------------
vars_pp <- c("peso_d0", "peso_d10", "peso_d21", "ganancia_total")
dibujar("f6b1_matriz_dispersion", function() {
  pairs(por_pollito[, vars_pp], pch = 19, col = adjustcolor("steelblue", 0.7),
        main = "Matriz de dispersion (por_pollito)")
}, ancho = 1000, alto = 900)

R_pp <- cor(por_pollito[, vars_pp])
cat("\n-- Correlaciones (por_pollito) --\n"); print(round(R_pp, 3))

# QUE HACE: mapa de calor con image(); escribe r en cada celda con text().
mapa_calor <- function(m, titulo_g) {
  n <- ncol(m)
  paleta <- colorRampPalette(c("firebrick", "white", "steelblue"))(100)
  par(mar = c(5, 8, 4, 2))
  image(1:n, 1:n, t(m[n:1, ]), col = paleta, zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "", main = titulo_g)
  axis(1, at = 1:n, labels = colnames(m))
  axis(2, at = 1:n, labels = rev(rownames(m)), las = 1)
  for (i in 1:n) for (j in 1:n) text(j, n - i + 1, sprintf("%.2f", m[i, j]))
  box()
}
dibujar("f6b2_mapa_calor", function() mapa_calor(R_pp, "Correlaciones (por_pollito)"), ancho = 900, alto = 750)
# INTERPRETACION (6b): reviso el signo y el valor de las correlaciones para saber
# si los pollitos con mayor peso en una fecha tienden a mantener esa ventaja despues.
# Es esperable que ganancia_total se relacione con peso_d21 porque se calcula restando
# el peso inicial al final; por tanto, comparten parte de la misma informacion. La
# correlacion entre peso_d0 y peso_d21 indica si el peso inicial ayuda a anticipar,
# aunque no determina por si solo, el peso final.


# ==============================================================================
# FASE 7. ANALISIS MULTIVARIADO
# ==============================================================================
encabezado("FASE 7. ANALISIS MULTIVARIADO")

# --- 7(a) Curvas de crecimiento promedio por dieta ----------------------------
# QUE HACE: tapply con DOS factores (dia y dieta) -> tabla de medias dia x dieta.
medias_dd <- tapply(pl$weight, list(pl$Time, pl$Diet), mean)
cat("\n-- Peso medio por dia y dieta (pl) --\n"); print(round(medias_dd, 2))
cat("\nPeso inicial (dia 0) por dieta:", round(medias_dd["0", ], 2), "\n")

# QUE HACE: matplot dibuja una linea por dieta. Como el eje X recibe los dias
#   REALES (dias_exp), la separacion entre el dia 20 y el 21 se respeta (1 dia).
dibujar("f7a_curvas_crecimiento", function() {
  matplot(dias_exp, medias_dd, type = "b", pch = 19, lty = 1, lwd = 2, col = colores_dieta,
          xaxt = "n", xlab = "Dia (Time)", ylab = "Peso promedio (g)",
          main = "Curvas de crecimiento promedio por dieta (pl)")
  axis(1, at = dias_exp)
  legend("topleft", legend = paste("Dieta", 1:4), col = colores_dieta, pch = 19, lty = 1, lwd = 2, bty = "n")
})

# CRITERIO EXPLICITO Y NUMERICO: "una dieta se separa de la dieta 1 el primer dia
#   (despues del dia 0) en que su peso medio la supera en mas de X %".
# QUE HACE: calcula la diferencia % de cada dieta vs dieta 1, dia por dia.
dif_rel <- (medias_dd[, -1] - medias_dd[, "1"]) / medias_dd[, "1"] * 100
cat("\n-- Diferencia % frente a la dieta 1, por dia --\n"); print(round(dif_rel, 2))

# QUE HACE: para un umbral dado, busca el primer dia (sin contar el dia 0) que lo supera.
primer_dia <- function(umbral) {
  apply(dif_rel[-1, ], 2, function(v) { i <- which(v > umbral)[1]; if (is.na(i)) NA else dias_exp[-1][i] })
}
for (u in c(5, 10, 15)) { cat("Primer dia con diferencia >", u, "%:\n"); print(primer_dia(u)) }
# INTERPRETACION (7a): uso un umbral del 10% frente a la dieta 1 para definir una
# diferencia que sea facil de distinguir de cambios pequenos entre promedios. Es
# un criterio descriptivo elegido para este ejercicio, no una frontera biologica.
# La tabla indica el primer dia en que cada dieta supera ese porcentaje. Tambien
# comparo los pesos del dia 0: si son parecidos, las diferencias posteriores son
# mas compatibles con un efecto asociado a la dieta, aunque no prueban causalidad.

# --- 7(b) PCA sobre pesos de los dias 0, 8, 14 y 21 ----------------------------
# QUE HACE: tabla ancha (una fila por pollito completo) con 4 pesos.
tabla_pca <- data.frame(Chick = ids_completos,
                        Diet  = por_pollito$Diet,
                        peso_d0  = unname(peso_en_dia(pl, 0)[ids_completos]),
                        peso_d8  = unname(peso_en_dia(pl, 8)[ids_completos]),
                        peso_d14 = unname(peso_en_dia(pl, 14)[ids_completos]),
                        peso_d21 = unname(peso_en_dia(pl, 21)[ids_completos]))
cat("\n-- Tabla para el PCA (primeras filas) --\n"); print(head(tabla_pca))
# NOTA DE LA GUIA: NO se incluye la ganancia_total junto con d0 y d21, porque es
#   exactamente d21 - d0 (dependencia lineal exacta y el PCA queda degenerado).

# QUE HACE: prcomp con scale. = TRUE estandariza (media 0, desv 1) para que ninguna
#   variable domine solo por tener mayor escala (los pesos finales son mucho mas grandes).
vars_pca <- c("peso_d0", "peso_d8", "peso_d14", "peso_d21")
pca <- prcomp(tabla_pca[, vars_pca], scale. = TRUE)
var_exp <- pca$sdev^2 / sum(pca$sdev^2)
cat("\n-- Varianza explicada --\n")
print(data.frame(PC = paste0("PC", 1:4), varianza = round(var_exp, 3), acumulada = round(cumsum(var_exp), 3)), row.names = FALSE)
cat("\n-- Cargas --\n"); print(round(pca$rotation, 3))
dibujar("f7b_pca", function() {
  plot(pca$x[, 1], pca$x[, 2], col = colores_dieta[as.character(tabla_pca$Diet)], pch = 19,
       xlab = paste0("PC1 (", round(100 * var_exp[1], 1), "%)"),
       ylab = paste0("PC2 (", round(100 * var_exp[2], 1), "%)"),
       main = "PCA: dias 0, 8, 14 y 21 (por dieta)")
  abline(h = 0, v = 0, lty = 3)
  legend("topright", legend = paste("Dieta", 1:4), col = colores_dieta, pch = 19, bty = "n")
})
# INTERPRETACION (7b): sumo la varianza explicada por PC1 y PC2 para conocer cuanta
# informacion de los cuatro momentos queda resumida en el plano. Las cargas indican
# que dias contribuyen mas a cada componente. Si PC1 tiene cargas del mismo signo,
# puede representar el nivel general de peso o tamano. PC2 puede reflejar diferencias
# en la trayectoria entre momentos, segun sus cargas. En el grafico reviso si las
# dietas forman grupos separados o si sus pollitos se mezclan.


# ==============================================================================
# FASE 8. SENSIBILIDAD (EFECTO DE EXCLUIR POLLITOS INCOMPLETOS)
# ==============================================================================
encabezado("FASE 8. SENSIBILIDAD")

# --- 8(a) Promedios por dieta: todos (pollitos) vs completos (pl) -------------
# QUE HACE: media de weight por dieta, opcionalmente solo en ciertos dias.
media_dieta <- function(base, dias = NULL) {
  if (!is.null(dias)) base <- base[base$Time %in% dias, ]
  tapply(base$weight, base$Diet, mean)
}
comparar <- function(dias = NULL) {
  a <- media_dieta(pollitos, dias); b <- media_dieta(pl, dias)
  data.frame(dieta = names(a), todos = round(a, 2), completos = round(b, 2),
             dif_pct = round((b - a) / a * 100, 2), row.names = NULL)
}
cat("\n(i) Promedio de TODAS las mediciones:\n"); print(comparar())
cat("\n(ii) Promedio en los dias 10 y 20:\n"); print(comparar(c(10, 20)))
cat("\nSolo dia 21 (no informativo):\n"); print(comparar(21))
# EXPLICACION (8a): comparar solamente el dia 21 no permite medir el efecto de la
# exclusion, porque los pollitos que abandonaron antes no tienen un peso registrado
# en ese dia. Por eso, tanto la base completa como pl terminan incluyendo los mismos
# animales para ese corte. Los dias 10 y 20 y el promedio de todas las mediciones
# permiten observar mejor si excluir registros cambia los resultados.

# --- 8(b) Ultimo peso de cada excluido vs promedio de su dieta a esa edad -----
cat("\n-- Pollitos excluidos --\n")
for (id in ids_incompletos) {
  sub <- pollitos[pollitos$Chick == id, ]
  ult <- sub[which.max(sub$Time), ]
  prom <- mean(pl$weight[pl$Diet == ult$Diet & pl$Time == ult$Time])
  cat(sprintf("Pollito %s (Dieta %s): ultimo dia %d, peso %d g vs promedio completos de su dieta %.1f g (%.1f%%)\n",
              id, ult$Diet, ult$Time, ult$weight, prom, 100 * (ult$weight - prom) / prom))
}
# INTERPRETACION (8b): comparo el ultimo peso observado de cada pollito excluido
# con el promedio de los pollitos completos de su misma dieta y edad. Si varios
# excluidos estaban por debajo de ese promedio, la desercion pudo retirar animales
# de menor peso y aumentar el promedio de los que permanecieron. Si estaban por
# encima, podria ocurrir lo contrario. Con esta comparacion evalúo si la exclusion
# puede cambiar la posicion de las dietas, sin asumir que la desercion fue aleatoria.


# ==============================================================================
# FASE 9. CONCLUSIONES
# ==============================================================================
encabezado("FASE 9. CIFRAS PARA TUS CONCLUSIONES")

cat("\n1) Crecimiento: peso medio dia 0 =", round(mean(pl$weight[pl$Time == 0]), 1),
    "g; dia 21 =", round(mean(pl$weight[pl$Time == 21]), 1), "g; r(Time, weight) =", round(r_tw, 3), "\n")
cat("2) Dietas al dia 21 (media, dif vs dieta 1):\n"); print(data.frame(media = tab3b[, "media"], CV = tab3b[, "CV_pct"]))
cat("   Diferencias % vs dieta 1:", round(dif_pct, 1), "\n")
cat("3) Atipicos Tukey en d21:", length(g), "| CV por dieta arriba (homogeneidad)\n")
cat("4) Incompletos:", round(pct_pollitos, 1), "% de pollitos,", round(pct_filas, 2), "% de filas\n")
# CONCLUSIONES (maximo 3):
# 1. El peso de los pollitos aumenta a lo largo del experimento: la media del dia 0
#    y la del dia 21, junto con la correlacion entre Time y weight, resumen esa
#    evolucion. Las curvas por dieta permiten observar si el ritmo de crecimiento
#    fue parecido o si algunos grupos se separaron durante el seguimiento.
# 2. La comparacion del dia 21 permite identificar que dieta obtuvo el mayor peso
#    promedio y revisar si ese resultado fue homogeneo mediante la desviacion
#    estandar y el CV. Los valores atipicos muestran pollitos con pesos extremos,
#    pero no deben eliminarse sin comprobar que sean errores.
# 3. La exclusion de pollitos incompletos puede afectar los promedios si quienes
#    abandonaron tenian pesos diferentes a los que continuaron. Los resultados deben
#    interpretarse con cuidado porque hay pocos animales por dieta, las mediciones
#    repetidas del mismo pollito no son independientes y el experimento no permite
#    generalizar automaticamente a todas las poblaciones o condiciones.

cat("\nFIN. Figuras guardadas en:", normalizePath(carpeta_fig), "\n")