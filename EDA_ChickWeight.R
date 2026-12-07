# =====================================================================
# Guía de Aprendizaje N.° 2 - Actividad 2.4.2
# Análisis exploratorio de datos (EDA) del conjunto ChickWeight
# Procesamiento de Datos para Modelos de Inteligencia Artificial - SENA
# Integrantes: [Nombre 1], [Nombre 2], [Nombre 3]
# ---------------------------------------------------------------------
# ChickWeight viene incluido en R. Tiene 578 filas en formato largo:
#   weight : peso del pollito en gramos
#   Time   : día de la medición (0, 2, 4, ..., 20 y 21)
#   Chick  : identificador del pollito (50 pollitos)
#   Diet   : dieta asignada (1 = control, 2, 3 y 4 = suplementadas)
# El script solo usa funciones de R base, así que no hay que instalar
# paquetes adicionales.
# =====================================================================

pollitos <- as.data.frame(ChickWeight)
# En R, Chick viene como factor ordenado por peso final; lo pasamos a un
# factor normal ordenado por número de pollito para que sea más fácil leerlo
pollitos$Chick <- factor(as.character(pollitos$Chick),
                         levels = sort(unique(as.numeric(as.character(pollitos$Chick)))))
colores_dieta <- c("#e41a1c", "#377eb8", "#4daf4a", "#984ea3")

# =====================================================================
# FASE 1. CONOCER LOS DATOS
# =====================================================================
cat("\n==== FASE 1. Conocer los datos ====\n")

# (a) Primeras y últimas filas, dimensiones, estructura y resumen
print(head(pollitos))
print(tail(pollitos))
print(dim(pollitos))
str(pollitos)
print(summary(pollitos))
cat("Pollitos por dieta al inicio:\n")
print(table(unique(pollitos[, c("Chick", "Diet")])$Diet))

# Interpretación (a):
# - La base tiene 578 filas y 4 columnas. Cada fila es una medición:
#   el peso de un pollito en un día determinado.
# - weight y Time son numéricas (num); Chick y Diet son factores
#   (50 y 4 niveles).
# - Al inicio hay 50 pollitos: 20 en la dieta 1 y 10 en cada una de las
#   dietas 2, 3 y 4. El diseño no es balanceado, ya que la dieta de
#   control tiene el doble de animales.
# - El peso va de 35 a 373 gramos, con una media de 121,8 g y una
#   mediana de 103 g.

# (b) Pregunta guía:
# ¿Qué dieta genera mayor crecimiento al finalizar las tres semanas y qué
# tan homogéneos son los resultados dentro de cada grupo?
# Justificación: el experimento se diseñó para comparar dietas, así que
# la pregunta central es cuál produce pollitos más pesados. No basta con
# el promedio: también interesa saber si los resultados son parejos
# (poca dispersión), porque una dieta que da resultados muy variables es
# menos confiable para un productor.

# =====================================================================
# FASE 2. CALIDAD Y LIMPIEZA (REGISTROS INCOMPLETOS O DESERCIÓN)
# =====================================================================
cat("\n==== FASE 2. Calidad y limpieza ====\n")

# (a) Valores faltantes y registros duplicados
print(colSums(is.na(pollitos)))
cat("Filas duplicadas:", sum(duplicated(pollitos)), "\n")
cat("Pares pollito-día repetidos:", sum(duplicated(pollitos[, c("Chick", "Time")])), "\n")

# Interpretación (a):
# - No hay celdas vacías (0 NA en todas las columnas) ni filas
#   duplicadas. Tampoco hay un mismo pollito medido dos veces el mismo día.

# (b) Mediciones por pollito, creación de pl y d21
mediciones <- table(pollitos$Chick)
cat("Pollitos con menos de 12 mediciones:\n")
print(mediciones[mediciones < 12])
completos <- names(mediciones)[mediciones == 12]
pl <- subset(pollitos, Chick %in% completos)
pl$Chick <- droplevels(pl$Chick)
d21 <- subset(pollitos, Time == 21)
cat("Filas de pl:", nrow(pl), " Pollitos completos:", length(completos),
    " Filas de d21:", nrow(d21), "\n")
cat("¿Los pollitos de d21 son los mismos de pl?:",
    setequal(as.character(d21$Chick), completos), "\n")

# Interpretación (b):
# - Cinco pollitos no completan las 12 mediciones: el 8 (11), el 15 (8),
#   el 16 (7), el 18 (2) y el 44 (10).
# - pl queda con 45 pollitos y 540 filas (45 x 12), y d21 tiene 45 filas.
# - Los pollitos de d21 son exactamente los mismos de pl (TRUE): todos
#   los que llegaron al día 21 tienen las 12 mediciones. El pollito 8
#   tiene 11 mediciones porque le falta justamente la del día 21.

# (c) Porcentaje excluido y dietas de los pollitos excluidos
excluidos <- setdiff(levels(pollitos$Chick), completos)
pct_filas <- 100 * (1 - nrow(pl) / nrow(pollitos))
pct_pollitos <- 100 * length(excluidos) / nlevels(pollitos$Chick)
cat("Excluido: ", round(pct_filas, 2), "% de las filas y ",
    round(pct_pollitos, 2), "% de los pollitos\n", sep = "")
print(aggregate(Time ~ Chick + Diet, data = subset(pollitos, Chick %in% excluidos), FUN = max))

# Interpretación (c):
# - Al crear pl se excluye el 6,57 % de las filas (38 de 578) y el 10 %
#   de los pollitos (5 de 50). La unidad importa: los pollitos excluidos
#   abandonaron a mitad del estudio y por eso aportan pocas filas.
# - Cuatro de los excluidos son de la dieta 1 (pollitos 8, 15, 16 y 18)
#   y uno de la dieta 4 (pollito 44). Las dietas 2 y 3 no perdieron
#   ningún pollito.
# - No parece un patrón aleatorio: la deserción se concentra en la dieta
#   de control. Aunque esa dieta tiene 20 pollitos, perder 4 es el 20 %
#   de su grupo. En la fase 8 se revisa si los que abandonaron eran
#   pollitos más débiles.

# =====================================================================
# FASE 3. RESUMEN ESTADÍSTICO NUMÉRICO
# =====================================================================
cat("\n==== FASE 3. Resumen estadístico ====\n")

# (a) Resumen de weight con pl
resumen <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  c(n = length(x), media = mean(x), mediana = median(x), de = sd(x),
    CV = 100 * sd(x) / mean(x), min = min(x), Q1 = q[[1]], Q3 = q[[2]],
    max = max(x), IQR = IQR(x))
}
print(round(resumen(pl$weight), 2))
cat("Valores distintos de Time:", sort(unique(pl$Time)), "\n")

# Interpretación (a):
# - Con los 540 registros de pl, el peso tiene una media de 124,95 g,
#   una mediana de 106,5 g, una desviación de 71,93 g y un CV de 57,57 %.
#   Va de 39 a 373 g, con Q1 = 64, Q3 = 168,25 e IQR = 104,25 g.
# - Este CV tan alto no significa que los pollitos sean muy distintos
#   entre sí: mezcla pesos de recién nacidos con pesos de tres semanas.
# - Time solo toma los valores 0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20 y
#   21. Calcularle una media (10,92) o un CV no tiene sentido, porque no
#   es algo que se mida en el pollito: es el calendario fijo del
#   experimento, definido por los investigadores.

# (b) Peso al día 21 por dieta (d21)
tabla_d21 <- do.call(rbind, tapply(d21$weight, d21$Diet, function(x)
  c(n = length(x), media = mean(x), mediana = median(x), de = sd(x),
    CV = 100 * sd(x) / mean(x))))
print(round(tabla_d21, 2))
medias21 <- tabla_d21[, "media"]
print(round(cbind(dif_gramos = medias21 - medias21[1],
                  dif_porcentaje = 100 * (medias21 - medias21[1]) / medias21[1]), 2))

# Interpretación (b):
# - Al día 21, la dieta 1 (control) tiene un peso medio de 177,75 g,
#   la dieta 2 de 214,70 g, la dieta 3 de 270,30 g y la dieta 4 de
#   238,56 g.
# - Frente al control, la dieta 2 da 36,95 g más (+20,79 %), la dieta 4
#   60,81 g más (+34,21 %) y la dieta 3 92,55 g más (+52,07 %). Las tres
#   dietas suplementadas superan al control y la dieta 3 es la de mayor
#   peso final.
# - En homogeneidad, la dieta 4 es la más pareja (CV = 18,17 %), seguida
#   de la dieta 3 (26,50 %). Las dietas 1 (33,03 %) y 2 (36,39 %) son las
#   más variables. La dieta 4 da un peso algo menor que la 3, pero con
#   resultados más predecibles.

# =====================================================================
# FASE 4. ANÁLISIS UNIVARIADO
# =====================================================================
cat("\n==== FASE 4. Análisis univariado ====\n")

# (a) Histograma de weight (pl) con densidad, media y mediana
hist(pl$weight, breaks = seq(0, 400, by = 20), freq = FALSE, col = "wheat",
     border = "white", main = "Distribución del peso (pollitos completos)",
     xlab = "Peso (g)", ylab = "Densidad")
lines(density(pl$weight), lwd = 2, col = "brown")
abline(v = mean(pl$weight), col = "red", lwd = 2, lty = 2)
abline(v = median(pl$weight), col = "darkgreen", lwd = 2)
legend("topright", c("Densidad", "Media = 124,95", "Mediana = 106,5"),
       col = c("brown", "red", "darkgreen"), lty = c(1, 2, 1), lwd = 2, bty = "n")

# Interpretación (a):
# - La media (124,95 g) es mayor que la mediana (106,5 g) y el histograma
#   tiene una cola larga a la derecha: hay asimetría positiva.
# - La asimetría aparece porque se mezclan mediciones de todas las
#   edades. Hay muchos registros de los primeros días con pesos bajos y
#   muy parecidos (alrededor de 40 a 100 g), mientras que en las últimas
#   semanas los pesos son altos y muy dispersos. No es una población
#   única, sino 12 momentos distintos juntos.

# (b) Histogramas del peso al día 21 por dieta (mismas escalas)
par(mfrow = c(2, 2))
for (d in levels(d21$Diet)) {
  hist(d21$weight[d21$Diet == d], breaks = seq(50, 400, by = 25),
       xlim = c(50, 400), ylim = c(0, 5), col = colores_dieta[as.numeric(d)],
       border = "white", main = paste("Peso al día 21 - Dieta", d),
       xlab = "Peso (g)", ylab = "Frecuencia")
}
par(mfrow = c(1, 1))

# Barras agrupadas: pollitos al inicio vs. pollitos que completaron
inicio <- table(unique(pollitos[, c("Chick", "Diet")])$Diet)
final <- table(d21$Diet)
conteo <- rbind(Inicio = inicio, Completaron = final)
print(conteo)
bp <- barplot(conteo, beside = TRUE, col = c("gray70", "steelblue"), ylim = c(0, 23),
              names.arg = paste("Dieta", colnames(conteo)),
              main = "Pollitos al inicio y al final del estudio",
              xlab = "Dieta", ylab = "Número de pollitos")
text(bp, conteo, labels = conteo, pos = 3)
legend("topright", rownames(conteo), fill = c("gray70", "steelblue"), bty = "n")

# Interpretación (b):
# - En los histogramas del día 21 se ve que la dieta 1 se concentra en
#   pesos bajos y medios (de 96 a 305 g), la dieta 3 está desplazada a
#   la derecha (de 147 a 373 g) y la dieta 4 está más agrupada (de 196 a
#   322 g). La dieta 2 es la más dispersa (de 74 a 331 g).
# - El gráfico de barras muestra que la dieta 1 pasó de 20 a 16
#   pollitos, la dieta 4 de 10 a 9, y las dietas 2 y 3 terminaron con los
#   10 que empezaron.

# (c) Normalidad del peso al día 21 (Q-Q) y CV por día
qqnorm(d21$weight, pch = 19, col = colores_dieta[d21$Diet],
       main = "Gráfico Q-Q del peso al día 21")
qqline(d21$weight, lwd = 2)
legend("topleft", paste("Dieta", 1:4), col = colores_dieta, pch = 19, bty = "n")
print(shapiro.test(d21$weight))

cv_dias <- sapply(c(0, 10, 21), function(t) {
  w <- pl$weight[pl$Time == t]
  c(dia = t, media = mean(w), de = sd(w), CV = 100 * sd(w) / mean(w))
})
print(round(cv_dias, 2))
boxplot(weight ~ Time, data = pl, col = "lightyellow",
        main = "Peso por día (pollitos completos)", xlab = "Día", ylab = "Peso (g)")

# Interpretación (c):
# - En el gráfico Q-Q los puntos siguen bastante bien la línea, y la
#   prueba de Shapiro-Wilk da p = 0,87, así que no hay evidencia contra
#   la normalidad del peso al día 21 tomado en conjunto.
# - Pero hay que confiar con cautela: son solo 45 pollitos en total y
#   entre 9 y 16 por dieta. Con tan pocos datos las pruebas de
#   normalidad tienen poca capacidad para detectar desviaciones, y
#   además se mezclan cuatro grupos con medias distintas.
# - El CV del peso pasa de 2,77 % el día 0 a 20,43 % el día 10 y
#   32,70 % el día 21. La desviación absoluta crece mucho más: de 1,14 g
#   a 22,49 g y a 71,51 g.
# - Esto se explica porque todos los pollitos nacen con un peso casi
#   igual (unos 41 g), pero cada uno crece a un ritmo distinto según su
#   dieta y su genética. Las diferencias se van acumulando día a día, por
#   eso los diagramas de caja se hacen cada vez más altos.

# =====================================================================
# FASE 5. VALORES ATÍPICOS (REGLA DE TUKEY)
# =====================================================================
cat("\n==== FASE 5. Valores atípicos ====\n")

# (a) Función 1,5 x IQR aplicada al peso del día 21
es_atipico <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  !is.na(x) & (x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
}
cat("Atípicos globales en d21:", sum(es_atipico(d21$weight)), "\n")
print(d21[es_atipico(d21$weight), ])
for (d in levels(d21$Diet)) {
  s <- d21[d21$Diet == d, ]
  q <- quantile(s$weight, c(0.25, 0.75)); iqr <- q[2] - q[1]
  cat("Dieta", d, "- límites: [", q[1] - 1.5 * iqr, ",", q[2] + 1.5 * iqr,
      "]  atípicos:", sum(es_atipico(s$weight)), "\n")
}

# Interpretación (a):
# - No se encontró ningún valor atípico, ni a nivel global ni dentro de
#   ninguna dieta. Todos los pesos del día 21 quedan dentro de los
#   límites de Tukey. Por ejemplo, para la dieta 1 los límites van de
#   32,5 a 312,5 g, y su pollito más liviano (96 g) y el más pesado
#   (305 g) están dentro.

# (b) Diagramas de caja del peso por dieta (d21)
boxplot(weight ~ Diet, data = d21, col = colores_dieta,
        main = "Peso al día 21 por dieta", xlab = "Dieta", ylab = "Peso (g)")
stripchart(weight ~ Diet, data = d21, vertical = TRUE, method = "jitter",
           pch = 19, cex = 0.7, add = TRUE)

# Interpretación (b):
# - En los diagramas no aparecen puntos fuera de los bigotes. Los valores
#   más extremos, como el pollito de 74 g en la dieta 2 o el de 373 g en
#   la dieta 3, son biológicamente posibles: hay pollitos que crecen
#   excepcionalmente bien y otros que se quedan rezagados. No parecen
#   errores de medición.
# - La limitación es que con 9 a 16 datos por grupo los cuartiles son
#   poco estables: un solo pollito cambia mucho el IQR, y el IQR amplio
#   de grupos pequeños hace que casi nada se marque como atípico. Con
#   pocos datos, la regla de Tukey debe complementarse con el criterio
#   del investigador.

# =====================================================================
# FASE 6. ANÁLISIS BIVARIADO
# =====================================================================
cat("\n==== FASE 6. Análisis bivariado ====\n")

# (a) Dispersión Time vs weight (pl) por dieta, recta y r
plot(jitter(pl$Time, 0.6), pl$weight, pch = 19, cex = 0.7,
     col = adjustcolor(colores_dieta[pl$Diet], 0.7),
     main = "Peso según el día del experimento", xlab = "Día", ylab = "Peso (g)")
modelo <- lm(weight ~ Time, data = pl)
abline(modelo, lwd = 2)
r_tw <- cor(pl$Time, pl$weight)
mtext(paste("r =", round(r_tw, 2)), side = 3, line = 0.2)
legend("topleft", paste("Dieta", 1:4), col = colores_dieta, pch = 19, bty = "n")
cat("r(Time, weight) =", round(r_tw, 4), "\n")
print(coef(modelo))

# Interpretación (a):
# - La relación es positiva y fuerte: r = 0,84. La recta indica que los
#   pollitos ganan en promedio unos 8,9 g por día.
# - La nube de puntos se abre en forma de embudo: al principio todos los
#   pesos están juntos y al final están muy dispersos. También se ve que
#   los puntos de las dietas 3 y 4 quedan por encima de los de la dieta 1.
# - Este r sirve solo como descripción: cada pollito aparece 12 veces,
#   así que las mediciones no son independientes, y la variación crece
#   con la edad. No se debe usar para hacer pruebas de significancia.

# (b) Matriz de dispersión y mapa de calor (por_pollito)
w0 <- pl[pl$Time == 0, c("Chick", "Diet", "weight")]
w10 <- pl[pl$Time == 10, c("Chick", "weight")]
w21 <- pl[pl$Time == 21, c("Chick", "weight")]
por_pollito <- merge(merge(w0, w10, by = "Chick"), w21, by = "Chick")
names(por_pollito) <- c("Chick", "Diet", "peso0", "peso10", "peso21")
por_pollito$ganancia <- por_pollito$peso21 - por_pollito$peso0
print(head(por_pollito))
vars <- c("peso0", "peso10", "peso21", "ganancia")
pairs(por_pollito[vars], pch = 19, col = colores_dieta[por_pollito$Diet],
      main = "Matriz de dispersión por pollito")
mat_cor <- cor(por_pollito[vars])
print(round(mat_cor, 2))
paleta <- colorRampPalette(c("#2166ac", "white", "#b2182b"))(41)
par(mar = c(5, 7, 4, 2))                  # margen izquierdo para los nombres
image(1:4, 1:4, mat_cor[, 4:1], col = paleta, zlim = c(-1, 1), axes = FALSE,
      main = "Mapa de calor de correlaciones", xlab = "", ylab = "")
axis(1, 1:4, vars); axis(2, 1:4, rev(vars), las = 1)
text(rep(1:4, 4), rep(1:4, each = 4), sprintf("%.2f", mat_cor[, 4:1]), cex = 1.2)
par(mar = c(5, 4, 4, 2) + 0.1)            # margen por defecto

# Interpretación (b):
# - El peso al día 10 se relaciona positivamente con el peso al día 21
#   (r = 0,69): los pollitos que van adelante a mitad del experimento
#   suelen terminar más pesados.
# - La ganancia total y el peso al día 21 tienen r = 1,00 (redondeado).
#   Esto se debe a que la ganancia está construida a partir del peso
#   final (ganancia = peso21 - peso0), y como el peso inicial casi no
#   varía (de unos 39 a 43 g), la ganancia es prácticamente el peso final
#   menos una constante.
# - El peso inicial no anticipa el peso final: la correlación es débil
#   y además negativa (r = -0,30). Nacer un poco más pesado no da
#   ventaja; lo que pesa es cómo crece cada pollito, influido por la
#   dieta.

# =====================================================================
# FASE 7. ANÁLISIS MULTIVARIADO
# =====================================================================
cat("\n==== FASE 7. Análisis multivariado ====\n")

# (a) Curvas de crecimiento promedio por dieta (eje X con días reales)
medias <- tapply(pl$weight, list(Dia = pl$Time, Dieta = pl$Diet), mean)
dias <- as.numeric(rownames(medias))
matplot(dias, medias, type = "b", pch = 19, lty = 1, lwd = 2, col = colores_dieta,
        main = "Curvas de crecimiento promedio por dieta",
        xlab = "Día", ylab = "Peso promedio (g)", xaxt = "n")
axis(1, at = dias)
legend("topleft", paste("Dieta", 1:4), col = colores_dieta, lwd = 2, pch = 19, bty = "n")
print(round(medias, 1))
dif_pct <- 100 * (medias - medias[, 1]) / medias[, 1]
print(round(dif_pct, 1))
# Criterio: primer día en que la dieta supera en más de 10 % a la dieta 1
primer_dia <- apply(dif_pct[, 2:4], 2, function(x) dias[which(x > 10)[1]])
print(primer_dia)

# Interpretación (a):
# - El eje X usa los días reales, por eso el último tramo (del día 20 al
#   21) es más corto que los demás.
# - Al día 0 las cuatro dietas parten de pesos casi iguales: 41,6; 40,7;
#   40,8 y 40,9 g (diferencias de menos del 2,1 %). Por eso las
#   diferencias posteriores se pueden atribuir a la dieta y no a la
#   condición inicial.
# - Criterio: decimos que una dieta "se separa" del control el primer día
#   en que su peso promedio supera en más del 10 % al de la dieta 1.
#   Elegimos 10 % porque es una diferencia que ya tiene importancia
#   práctica para un productor y está muy por encima de la diferencia
#   del día 0. Además, verificamos que la diferencia se mantenga por
#   encima de ese valor en los días siguientes.
# - Según la tabla, la dieta 4 se separa primero, en el día 4 (+13,7 %),
#   y las dietas 2 y 3 en el día 6 (+11,4 % y +15,1 %). En las tres la
#   diferencia ya no vuelve a bajar del 10 %.
# - La dieta 4 lidera hasta el día 14 (ese día casi empata con la 3:
#   164,4 frente a 164,5 g), pero desde el día 16 la dieta 3
#   la supera y termina como la de mayor peso (270,3 g frente a 238,6 g
#   al día 21).

# (b) PCA con los pesos de los días 0, 8, 14 y 21 (pollitos completos)
ancho <- reshape(pl[pl$Time %in% c(0, 8, 14, 21), c("Chick", "Diet", "Time", "weight")],
                 idvar = c("Chick", "Diet"), timevar = "Time", direction = "wide")
print(head(ancho))
# Estandarizamos porque la varianza del peso crece mucho con la edad;
# sin estandarizar, el día 21 dominaría el PCA solo por su escala.
pca <- prcomp(ancho[, c("weight.0", "weight.8", "weight.14", "weight.21")], scale. = TRUE)
print(summary(pca))
print(round(pca$rotation, 3))
plot(pca$x[, 1], pca$x[, 2], pch = 19, cex = 1.3, col = colores_dieta[ancho$Diet],
     main = "PCA de las curvas de peso: PC1 vs. PC2",
     xlab = "PC1 (67,0 %)", ylab = "PC2 (22,5 %)")
abline(h = 0, v = 0, lty = 2, col = "gray60")
legend("topright", paste("Dieta", 1:4), col = colores_dieta, pch = 19, bty = "n")
print(aggregate(round(pca$x[, 1:2], 2), list(Dieta = ancho$Diet), mean))

# Interpretación (b):
# - No incluimos al tiempo el peso inicial, el final y la ganancia,
#   porque la ganancia es la resta exacta de los otros dos y el PCA
#   quedaría degenerado.
# - PC1 explica el 67,0 % de la varianza y PC2 el 22,5 %; juntos
#   explican el 89,5 %.
# - En PC1 los pesos de los días 8, 14 y 21 tienen cargas parecidas
#   (0,541; 0,592 y 0,544) y el día 0 una carga baja (-0,250). PC1
#   representa el crecimiento general del pollito: valores altos indican
#   pollitos que crecieron mucho.
# - PC2 está dominado por el peso al día 0 (-0,958), así que representa
#   el peso al nacer, que es independiente del crecimiento posterior.
# - Por dieta hay una tendencia pero no grupos separados: la dieta 1
#   tiene un PC1 medio de -1,09, la dieta 2 de -0,04 y las dietas 3 y 4
#   de 0,95 y 0,94. Los pollitos de las dietas 3 y 4 tienden a ubicarse a
#   la derecha (más crecimiento), pero hay bastante superposición.
#   (Los signos de las cargas pueden salir invertidos en otro equipo; la
#   interpretación no cambia.)

# =====================================================================
# FASE 8. ANÁLISIS DE SENSIBILIDAD (EXCLUIR POLLITOS INCOMPLETOS)
# =====================================================================
cat("\n==== FASE 8. Sensibilidad ====\n")

# (a) Promedios por dieta: todos los registros vs. pollitos completos
# (i) Promedio de todas las mediciones
todos <- tapply(pollitos$weight, pollitos$Diet, mean)
compl <- tapply(pl$weight, pl$Diet, mean)
print(round(cbind(todos = todos, completos = compl,
                  dif_pct = 100 * (compl - todos) / todos), 2))
# (ii) Promedio en dos días intermedios: 10 y 20
for (t in c(10, 20)) {
  a <- tapply(pollitos$weight[pollitos$Time == t], pollitos$Diet[pollitos$Time == t], mean)
  b <- tapply(pl$weight[pl$Time == t], pl$Diet[pl$Time == t], mean)
  n <- table(pollitos$Diet[pollitos$Time == t])
  cat("\nDía", t, "\n")
  print(round(cbind(n_todos = n, todos = a, completos = b, dif_pct = 100 * (b - a) / a), 2))
}

# Interpretación (a):
# - Criterio: la diferencia porcentual se calcula como
#   (completos - todos) / todos x 100, primero con el promedio de todas
#   las mediciones y luego con el promedio de los días 10 y 20.
# - Con todas las mediciones, al excluir a los incompletos el promedio de
#   la dieta 1 sube 4,87 % y el de la dieta 4 sube 2,27 %. Las dietas 2
#   y 3 no cambian, porque no perdieron pollitos.
# - En el día 10 la dieta 1 sube 4,51 % y la dieta 4 0,71 %. En el día
#   20 la dieta 1 sube 1,67 % (en ese día ya solo faltaba el pollito 8).
# - Comparar solo el día 21 no es informativo, porque los pollitos que
#   abandonaron no tienen medición ese día: el promedio del día 21 es el
#   mismo con o sin ellos y la diferencia siempre sería 0 %. El efecto de
#   la deserción solo se ve en los días en que todavía estaban.

# (b) Último peso de cada pollito excluido vs. promedio de su dieta a esa edad
ultimo <- do.call(rbind, lapply(excluidos, function(ch) {
  s <- pollitos[pollitos$Chick == ch, ]
  s[which.max(s$Time), ]
}))
ultimo$promedio_dieta <- mapply(function(d, t) mean(pl$weight[pl$Diet == d & pl$Time == t]),
                                ultimo$Diet, ultimo$Time)
ultimo$dif_pct <- round(100 * (ultimo$weight - ultimo$promedio_dieta) / ultimo$promedio_dieta, 1)
print(ultimo)

# Interpretación (b):
# - Los cinco pollitos excluidos estaban por debajo del promedio de su
#   dieta en su última medición: el 8 un 27,8 %, el 15 un 46,6 %, el 16
#   un 52,8 %, el 18 un 26,9 % (pesaba 35 g al día 2, menos que al
#   nacer) y el 44 un 30,2 %.
# - Por lo tanto, la deserción no parece aleatoria: abandonaron los
#   pollitos que estaban creciendo peor, posiblemente por enfermedad o
#   muerte.
# - Al excluirlos, la dieta 1 queda sobreestimada (sus resultados se ven
#   mejor de lo que fueron) y, en menor medida, también la dieta 4.
# - La conclusión sobre la mejor dieta no cambia: la dieta 3 sigue
#   siendo la de mayor peso. Incluso la ventaja de las dietas
#   suplementadas sobre el control sería algo mayor si se tuvieran en
#   cuenta los pollitos que abandonaron.

# =====================================================================
# FASE 9. CONCLUSIONES
# =====================================================================
# 1. Crecimiento en el tiempo: todos los pollitos parten de unos 41 g y
#    el peso aumenta de forma sostenida, unos 8,9 g por día en promedio
#    (r = 0,84 entre día y peso). La curva se acelera en la segunda
#    mitad del experimento.
# 2. Comparación entre dietas: al día 21 la dieta 3 alcanza el mayor
#    peso medio (270,3 g, +52,1 % frente al control), seguida de la
#    dieta 4 (238,6 g, +34,2 %), la dieta 2 (214,7 g, +20,8 %) y la
#    dieta 1 (177,8 g). Las dietas suplementadas se separan del control
#    desde los días 4 a 6 (criterio del 10 %). La dieta 4 lidera hasta
#    el día 14 y desde el día 16 la dieta 3 toma la ventaja.
# 3. Dispersión y atípicos: la dieta 4 es la más homogénea al día 21
#    (CV = 18,2 %) y la dieta 2 la más variable (CV = 36,4 %). La
#    dispersión crece con la edad (CV de 2,8 % al día 0 y 32,7 % al día
#    21). No se encontraron atípicos con la regla de Tukey.
# 4. Registros incompletos: 5 de los 50 pollitos (10 %) no terminaron
#    el estudio, 4 de ellos de la dieta 1, y todos estaban por debajo del
#    promedio de su dieta. Excluirlos sobreestima el promedio de la dieta
#    1 hasta en un 4,9 %, pero no cambia cuál es la mejor dieta.
# Limitaciones: hay muy pocos pollitos por dieta (entre 9 y 16 al
# final), lo que hace inestables las medias, los cuartiles y las pruebas
# de normalidad. Las mediciones son repetidas sobre los mismos animales y
# no son independientes, así que las correlaciones son solo
# descriptivas. La deserción no fue aleatoria, y el experimento
# corresponde a unas condiciones específicas, por lo que hay que tener
# precaución al generalizar los resultados a otras granjas o razas.
