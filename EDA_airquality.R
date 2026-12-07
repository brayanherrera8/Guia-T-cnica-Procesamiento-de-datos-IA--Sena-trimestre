# =====================================================================
# Guía de Aprendizaje N.° 2 - Actividad 2.4.1
# Análisis exploratorio de datos (EDA) del conjunto airquality
# Procesamiento de Datos para Modelos de Inteligencia Artificial - SENA
# Integrantes: [Nombre 1], [Nombre 2], [Nombre 3]
# ---------------------------------------------------------------------
# El conjunto airquality viene incluido en R. Contiene mediciones diarias
# de la calidad del aire en Nueva York entre mayo y septiembre de 1973:
#   Ozone   : ozono promedio (partes por mil millones, ppb)
#   Solar.R : radiación solar (langleys)
#   Wind    : velocidad promedio del viento (millas por hora)
#   Temp    : temperatura máxima diaria (grados Fahrenheit)
#   Month, Day : mes (5 a 9) y día de la medición
# El script solo usa funciones de R base, así que no hay que instalar
# paquetes adicionales.
# =====================================================================

datos <- airquality

# Variable Mes como factor con nombres, en orden cronológico
datos$Mes <- factor(datos$Month, levels = 5:9,
                    labels = c("May", "Jun", "Jul", "Ago", "Sep"))

num <- c("Ozone", "Solar.R", "Wind", "Temp")              # variables numéricas
colores_mes <- c("#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e")

# =====================================================================
# FASE 1. CONOCER LOS DATOS
# =====================================================================
cat("\n==== FASE 1. Conocer los datos ====\n")

# (a) Primeras y últimas filas, dimensiones, estructura y resumen
print(head(datos))
print(tail(datos))
print(dim(datos))
str(datos)
print(summary(datos))

# Tipo de cada variable y columnas con NA
print(sapply(datos, class))
print(colSums(is.na(datos)))

# Interpretación (a):
# - La base tiene 153 filas (días) y, con la variable Mes que creamos,
#   7 columnas. Cada fila es un día entre el 1 de mayo y el 30 de
#   septiembre de 1973.
# - Ozone, Solar.R, Temp, Month y Day son enteros (integer), Wind es
#   numérica con decimales (numeric) y Mes es un factor de 5 niveles.
# - Solo dos columnas tienen valores faltantes: Ozone (37 NA) y
#   Solar.R (7 NA). Wind, Temp, Month y Day están completas.
# - En el resumen se ve que la media de Ozone (42,13) es bastante mayor
#   que su mediana (31,5); eso ya anticipa una distribución sesgada
#   a la derecha.

# (b) Pregunta guía:
# ¿Cómo se relacionan la temperatura, el viento, la radiación solar y
# el mes con los niveles de ozono?
# Justificación: el ozono a nivel del suelo es un contaminante que se
# forma por reacciones químicas activadas por la luz del sol y el calor,
# y que se acumula cuando no hay viento que lo disperse. Por eso tiene
# sentido estudiarlo como variable objetivo y ver cuánto influyen las
# condiciones del clima y la época del año.

# =====================================================================
# FASE 2. CALIDAD Y LIMPIEZA DE LOS DATOS
# =====================================================================
cat("\n==== FASE 2. Calidad y limpieza ====\n")

# (a) Faltantes por columna (cantidad y %), filas con NA y duplicados
faltantes <- colSums(is.na(datos))
tabla_na <- data.frame(faltantes = faltantes,
                       porcentaje = round(100 * faltantes / nrow(datos), 2))
print(tabla_na)
filas_con_na <- sum(!complete.cases(datos))
cat("Filas con al menos un NA:", filas_con_na, "\n")
cat("Filas duplicadas:", sum(duplicated(datos)), "\n")

# Interpretación (a):
# - Ozone tiene 37 faltantes (24,18 %) y Solar.R 7 (4,58 %).
# - 42 filas tienen al menos un NA y no hay filas duplicadas.
# - El faltante de Ozone es alto: casi uno de cada cuatro días no tiene
#   medición de la variable que más nos interesa.

# (b) Copia limpia (sin NA) y porcentaje de filas perdidas
limpia <- na.omit(datos)
perdidas <- 100 * (1 - nrow(limpia) / nrow(datos))
cat("Filas originales:", nrow(datos), " Filas limpias:", nrow(limpia),
    " Porcentaje perdido:", round(perdidas, 2), "%\n")

# Interpretación (b):
# - La copia limpia queda con 111 filas, es decir, se pierde el 27,45 %
#   de los días.
# - Consideramos que es una decisión razonable para los análisis que
#   necesitan todas las variables a la vez (como el PCA), porque no
#   inventa valores. Pero no es neutral: como se verá en las fases 4 y 8,
#   casi todos los faltantes de Ozone están en junio, así que ese mes
#   queda con muy pocos datos. Por eso, en los análisis de una sola
#   variable trabajamos con la base original ignorando los NA, y usamos
#   la base limpia solo cuando es necesario.

# =====================================================================
# FASE 3. RESUMEN ESTADÍSTICO NUMÉRICO
# =====================================================================
cat("\n==== FASE 3. Resumen estadístico ====\n")

# (a) Tabla de resumen para las cuatro variables numéricas
resumen <- function(x) {
  x <- x[!is.na(x)]
  q <- quantile(x, c(0.25, 0.75))
  c(n = length(x), media = mean(x), mediana = median(x), de = sd(x),
    CV = 100 * sd(x) / mean(x), min = min(x), Q1 = q[[1]], Q3 = q[[2]],
    max = max(x), IQR = IQR(x))
}
tabla_resumen <- round(t(sapply(datos[num], resumen)), 2)
print(tabla_resumen)

# Interpretación (a):
# - Ozone es la variable que más varía en términos relativos: su CV es
#   de 78,3 %, contra 48,44 % de Solar.R, 35,38 % de Wind y apenas
#   12,15 % de Temp.
# - Usamos el coeficiente de variación (CV = desviación / media x 100)
#   porque las variables están en unidades y escalas diferentes (ppb,
#   langleys, mph y °F). La desviación estándar sola no permite
#   compararlas; el CV expresa la dispersión como porcentaje de la media,
#   así que sí son comparables.
# - La temperatura es muy estable (entre 56 y 97 °F), mientras que el
#   ozono va de 1 a 168 ppb.

# (b) Media, mediana y moda de Ozone, Temp y Wind por mes
moda <- function(x) {                 # valor más frecuente (primero si hay empate)
  x <- x[!is.na(x)]
  t <- table(x)
  as.numeric(names(t)[which.max(t)])
}
por_mes <- function(v) {
  round(do.call(rbind, tapply(datos[[v]], datos$Mes, function(x)
    c(media = mean(x, na.rm = TRUE), mediana = median(x, na.rm = TRUE),
      moda = moda(x)))), 2)
}
for (v in c("Ozone", "Temp", "Wind")) {
  cat("\n--", v, "por mes --\n")
  print(por_mes(v))
}

# Interpretación (b):
# - Los meses más cálidos son julio y agosto, con una temperatura media
#   de 83,90 y 83,97 °F. Los más frescos son mayo (65,55 °F) y
#   septiembre (76,90 °F).
# - En julio y agosto el ozono medio es de 59,12 y 59,96 ppb, más del
#   doble que en mayo (23,62 ppb) y junio (29,44 ppb).
# - El viento se comporta al revés: en julio y agosto es más bajo
#   (8,94 y 8,79 mph) que en mayo (11,62 mph).
# - Es decir, los meses calurosos y con menos viento son los de mayor
#   ozono. En agosto la mediana (52) queda por debajo de la media
#   (59,96), lo que indica que hay algunos días con valores muy altos.
# - La moda no es muy útil en estas variables: hay pocos datos por mes y
#   casi todos los valores se repiten una o dos veces, por eso salen
#   modas poco representativas como 9 ppb en agosto.

# =====================================================================
# FASE 4. ANÁLISIS UNIVARIADO
# =====================================================================
cat("\n==== FASE 4. Análisis univariado ====\n")
oz <- datos$Ozone

# (a) Histograma de Ozone con densidad, media y mediana
hist(oz, breaks = seq(0, 180, by = 10), freq = FALSE, col = "lightblue",
     border = "white", main = "Distribución del ozono",
     xlab = "Ozono (ppb)", ylab = "Densidad")
lines(density(oz, na.rm = TRUE), lwd = 2, col = "darkblue")
abline(v = mean(oz, na.rm = TRUE), col = "red", lwd = 2, lty = 2)
abline(v = median(oz, na.rm = TRUE), col = "darkgreen", lwd = 2)
legend("topright", c("Densidad", "Media = 42,13", "Mediana = 31,5"),
       col = c("darkblue", "red", "darkgreen"), lty = c(1, 2, 1), lwd = 2, bty = "n")
cat("Media:", mean(oz, na.rm = TRUE), " Mediana:", median(oz, na.rm = TRUE), "\n")

# Interpretación (a):
# - La media (42,13 ppb) es mayor que la mediana (31,5 ppb) y el
#   histograma tiene una cola larga hacia la derecha: hay asimetría
#   positiva (sesgo a la derecha).
# - Para el problema esto significa que la mayoría de los días tienen
#   niveles de ozono bajos o moderados, pero hay algunos días con niveles
#   muy altos que suben el promedio. Por eso la mediana describe mejor un
#   día típico, y los días extremos son justamente los que importan desde
#   el punto de vista de la salud.

# (b) Histogramas de Ozone por mes con las mismas escalas
par(mfrow = c(2, 3))
for (i in seq_along(levels(datos$Mes))) {
  m <- levels(datos$Mes)[i]
  hist(oz[datos$Mes == m], breaks = seq(0, 180, by = 15), xlim = c(0, 180),
       ylim = c(0, 16), col = colores_mes[i], border = "white",
       main = paste("Ozono -", m), xlab = "Ozono (ppb)", ylab = "Frecuencia")
}
par(mfrow = c(1, 1))
print(tapply(oz, datos$Mes, function(x) round(c(media = mean(x, na.rm = TRUE),
      mediana = median(x, na.rm = TRUE), de = sd(x, na.rm = TRUE)), 1)))

# Interpretación (b):
# - Centro: en mayo, junio y septiembre los valores se concentran por
#   debajo de 45 ppb (medianas de 18, 23 y 23). En julio y agosto el
#   centro se desplaza a la derecha (medianas de 60 y 52).
# - Dispersión: julio (de = 31,6) y agosto (de = 39,7) son mucho más
#   dispersos que junio (de = 18,2).
# - Forma: mayo, junio y septiembre siguen sesgados a la derecha, con
#   la mayoría de días bajos y pocos días altos. Julio es más simétrico.
# - Por lo tanto, la asimetría global del punto (a) aparece en buena
#   parte al mezclar meses fríos con valores bajos y meses calurosos con
#   valores altos, aunque dentro de algunos meses también hay sesgo.

# (c) Gráficos de barras: registros válidos y faltantes de Ozone por mes
validos <- tapply(!is.na(oz), datos$Mes, sum)
na_mes <- tapply(is.na(oz), datos$Mes, sum)
par(mfrow = c(1, 2))
b1 <- barplot(validos, col = colores_mes, ylim = c(0, 35),
              main = "Registros válidos de Ozone por mes",
              xlab = "Mes", ylab = "Cantidad de días")
text(b1, validos, labels = validos, pos = 3)
b2 <- barplot(na_mes, col = colores_mes, ylim = c(0, 35),
              main = "Faltantes (NA) de Ozone por mes",
              xlab = "Mes", ylab = "Cantidad de días")
text(b2, na_mes, labels = na_mes, pos = 3)
par(mfrow = c(1, 1))
print(rbind(validos = validos, faltantes = na_mes,
            pct_faltante = round(100 * na_mes / (validos + na_mes), 1)))

# Interpretación (c):
# - Septiembre es el mes con más datos válidos (29) y junio el que menos
#   tiene (solo 9).
# - El porcentaje de faltantes no es parejo: junio pierde el 70 % de sus
#   días (21 de 30), mientras que mayo, julio y agosto pierden el 16,1 %
#   y septiembre solo el 3,3 %.
# - Esto afecta la comparación entre meses: el promedio de junio se
#   calcula con apenas 9 días y puede no representar bien todo el mes.
#   Cualquier conclusión sobre junio debe tomarse con cuidado.

# (d) Diagramas de caja
# i. Ozone global en horizontal, con fivenum() e IQR
cinco <- fivenum(oz)
iqr_oz <- IQR(oz, na.rm = TRUE)
boxplot(oz, horizontal = TRUE, col = "lightblue",
        main = "Diagrama de caja del ozono", xlab = "Ozono (ppb)")
text(cinco, 1.3, labels = cinco, cex = 0.8)
mtext(paste0("fivenum: ", paste(cinco, collapse = " | "), "   IQR = ", iqr_oz),
      side = 3, line = 0.2, cex = 0.8)
print(cinco); cat("IQR:", iqr_oz, "\n")

# Interpretación (d.i):
# - Los cinco números de Tukey son: mínimo 1, bisagra inferior 18,
#   mediana 31,5, bisagra superior 63,5 y máximo 168. El IQR es de
#   45,25 ppb (con quantile).
# - La mediana está más cerca de la bisagra inferior y el bigote
#   derecho es más largo, otra señal del sesgo a la derecha. Se ven dos
#   puntos atípicos por encima de 122 ppb.

# ii. Ozone por mes en un mismo eje
boxplot(Ozone ~ Mes, data = datos, col = colores_mes,
        main = "Ozono por mes", xlab = "Mes", ylab = "Ozono (ppb)")

# Interpretación (d.ii):
# - Las cajas de julio y agosto están claramente más arriba y son más
#   altas (más dispersión) que las de mayo, junio y septiembre. Se
#   confirma el patrón estacional: el ozono sube en pleno verano y baja
#   al inicio y al final del periodo.

# iii. Las cuatro variables estandarizadas con scale()
boxplot(scale(datos[num]), col = c("lightblue", "khaki", "lightgreen", "salmon"),
        main = "Variables estandarizadas (puntaje z)", ylab = "Puntaje z")
abline(h = 0, lty = 2, col = "gray40")

# Interpretación (d.iii):
# - Al estandarizar, todas las variables quedan con media 0 y desviación
#   1, y se pueden comparar sus formas en un mismo eje. Ozone es la más
#   asimétrica, con atípicos por encima de +3. Wind tiene algunos
#   atípicos altos. Solar.R está sesgada hacia la izquierda (mediana por
#   encima de la media) y Temp es la más simétrica.

# =====================================================================
# FASE 5. VALORES ATÍPICOS (REGLA DE TUKEY)
# =====================================================================
cat("\n==== FASE 5. Valores atípicos ====\n")

# (a) Función basada en 1.5 x IQR que ignora los NA
atipicos_tukey <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  li <- q[1] - 1.5 * iqr
  ls <- q[2] + 1.5 * iqr
  which(!is.na(x) & (x < li | x > ls))    # posiciones de los atípicos
}
cat("Atípicos globales por variable:\n")
print(sapply(datos[num], function(x) length(atipicos_tukey(x))))
cat("Atípicos de Ozone dentro de cada mes:\n")
print(tapply(datos$Ozone, datos$Mes, function(x) length(atipicos_tukey(x))))
print(datos[atipicos_tukey(datos$Ozone), c("Mes", "Day", num)])
print(datos[atipicos_tukey(datos$Wind), c("Mes", "Day", num)])

# Interpretación (a):
# - A nivel global, Ozone tiene 2 atípicos (135 ppb el 1 de julio y
#   168 ppb el 25 de agosto), Wind tiene 3 (días muy ventosos: 20,1;
#   18,4 y 20,7 mph) y Solar.R y Temp no tienen ninguno.
# - Al aplicar la regla dentro de cada mes cambian los resultados: mayo,
#   junio y agosto tienen 1 atípico cada uno, julio ninguno y septiembre
#   4. Lo que es raro en un mes no necesariamente lo es en otro. Por
#   ejemplo, los valores de 73 a 96 ppb de inicios de septiembre son
#   normales en julio, pero atípicos para septiembre.

# (b) Diagramas de caja por mes y fecha del valor máximo
boxplot(Ozone ~ Mes, data = datos, col = colores_mes,
        main = "Atípicos de ozono por mes (regla de Tukey)",
        xlab = "Mes", ylab = "Ozono (ppb)")
fila_max <- which.max(datos$Ozone)
points(as.numeric(datos$Mes[fila_max]), datos$Ozone[fila_max], pch = 19, col = "red", cex = 1.5)
text(as.numeric(datos$Mes[fila_max]) - 0.15, datos$Ozone[fila_max], "Máx: 25 de agosto (168 ppb)",
     pos = 2, cex = 0.8, col = "red")
print(datos[fila_max, ])
print(round(sapply(datos[num], median, na.rm = TRUE), 1))

# Interpretación (b):
# - El valor máximo de ozono (168 ppb) ocurrió el 25 de agosto. Ese día
#   la radiación solar fue alta (238 langleys, por encima de la mediana
#   de 205), el viento fue muy bajo (3,4 mph, contra una mediana de 9,7)
#   y la temperatura fue de 81 °F.
# - El otro extremo global (135 ppb, 1 de julio) también tuvo mucha
#   radiación (269) y poco viento (4,1 mph). Los atípicos de septiembre
#   (1 al 4) coinciden con temperaturas de 91 a 93 °F y viento bajo.
# - Estas condiciones son justamente las que favorecen la formación y
#   acumulación de ozono, así que los extremos parecen fenómenos reales
#   y no errores de medición.
# - Decisión: conservamos los atípicos. Eliminarlos haría desaparecer
#   los episodios de contaminación más fuertes, que son los más
#   importantes para entender el problema.

# =====================================================================
# FASE 6. ANÁLISIS BIVARIADO
# =====================================================================
cat("\n==== FASE 6. Análisis bivariado ====\n")

# (a) Dispersión Temp vs Ozone coloreada por mes, con recta de tendencia
plot(datos$Temp, datos$Ozone, col = colores_mes[datos$Mes], pch = 19,
     main = "Temperatura vs. ozono", xlab = "Temperatura (°F)", ylab = "Ozono (ppb)")
modelo <- lm(Ozone ~ Temp, data = datos)       # lm ignora las filas con NA
abline(modelo, lwd = 2)
legend("topleft", levels(datos$Mes), col = colores_mes, pch = 19, title = "Mes", bty = "n")
r_temp <- cor(datos$Temp, datos$Ozone, use = "complete.obs")
mtext(paste("r =", round(r_temp, 2)), side = 3, line = 0.2)
cat("r(Temp, Ozone) =", round(r_temp, 4), " con n =",
    sum(complete.cases(datos$Temp, datos$Ozone)), "\n")
print(coef(modelo))
cat("R2 lineal:", round(summary(modelo)$r.squared, 3),
    " R2 cuadrático:", round(summary(lm(Ozone ~ Temp + I(Temp^2), datos))$r.squared, 3), "\n")

# Interpretación (a):
# - Valores faltantes: usamos use = "complete.obs", es decir, solo los
#   116 días que tienen dato de ozono (Temp no tiene faltantes). No
#   imputamos valores para no inventar ozono.
# - La relación es positiva (a más temperatura, más ozono) y fuerte:
#   r = 0,70. La recta indica que por cada grado Fahrenheit adicional el
#   ozono sube en promedio 2,43 ppb.
# - La forma no es del todo lineal: por debajo de 75 °F el ozono casi no
#   cambia y por encima de 80 °F se dispara. El modelo cuadrático explica
#   el 54,4 % de la variación contra 48,8 % del lineal, así que la
#   relación es más bien curva.

# (b) Matriz de dispersión y mapa de calor de correlaciones
pairs(datos[num], col = colores_mes[datos$Mes], pch = 19, cex = 0.6,
      main = "Matriz de dispersión")
mat_cor <- cor(datos[num], use = "pairwise.complete.obs")
print(round(mat_cor, 2))
paleta <- colorRampPalette(c("#2166ac", "white", "#b2182b"))(41)
par(mar = c(5, 7, 4, 2))                  # margen izquierdo para los nombres
image(1:4, 1:4, mat_cor[, 4:1], col = paleta, zlim = c(-1, 1), axes = FALSE,
      main = "Mapa de calor de correlaciones (r de Pearson)", xlab = "", ylab = "")
axis(1, 1:4, num); axis(2, 1:4, rev(num), las = 1)
text(rep(1:4, 4), rep(1:4, each = 4), sprintf("%.2f", mat_cor[, 4:1]), cex = 1.2)
par(mar = c(5, 4, 4, 2) + 0.1)            # margen por defecto

# Interpretación (b):
# - Faltantes: usamos pairwise.complete.obs, es decir, cada par se
#   calcula con todos los días que tienen ambos datos. Así no perdemos
#   información de Wind y Temp, que están completas. Con la base limpia
#   (complete.obs) los valores cambian muy poco (por ejemplo,
#   Ozone-Wind pasa de -0,60 a -0,61), así que la decisión no altera
#   las conclusiones.
# - La asociación positiva más fuerte es Ozone-Temp (r = 0,70): el
#   calor acelera las reacciones químicas que forman el ozono.
# - La negativa más fuerte es Ozone-Wind (r = -0,60): el viento
#   dispersa los contaminantes, así que los días ventosos tienen menos
#   ozono.
# - También hay una relación negativa moderada entre Wind y Temp
#   (r = -0,46): los días ventosos suelen ser más frescos.
# - Solar.R tiene una relación positiva más débil con Ozone (r = 0,35),
#   porque la luz es necesaria para formar ozono pero no basta por sí
#   sola.

# =====================================================================
# FASE 7. ANÁLISIS MULTIVARIADO
# =====================================================================
cat("\n==== FASE 7. Análisis multivariado ====\n")

# (a) Temp (X), Ozone (Y), Wind como tamaño y color por mes
tam <- 0.5 + 2.5 * (datos$Wind - min(datos$Wind)) / diff(range(datos$Wind))   # tamaño según viento
plot(datos$Temp, datos$Ozone, pch = 21, bg = adjustcolor(colores_mes[datos$Mes], 0.7),
     cex = tam, main = "Temperatura, ozono y viento",
     xlab = "Temperatura (°F)", ylab = "Ozono (ppb)")
legend("topleft", levels(datos$Mes), pt.bg = colores_mes, pch = 21, title = "Mes", bty = "n")
legend("top", c("Viento bajo", "Viento alto"), pch = 21, pt.cex = c(0.8, 3), bty = "n",
       horiz = TRUE)
r_mes <- sapply(split(datos, datos$Mes), function(d) cor(d$Temp, d$Ozone, use = "complete.obs"))
cat("Correlación Temp-Ozone por mes:\n"); print(round(r_mes, 2))
cat("Correlación global:", round(r_temp, 2), "\n")
print(aggregate(cbind(Ozone, Temp, Wind) ~ I(Ozone >= 80), data = datos, FUN = mean))

# Interpretación (a):
# - Los valores altos de ozono aparecen en la esquina superior derecha:
#   días calurosos (más de 80 °F), casi todos de julio y agosto, y con
#   puntos pequeños, es decir, poco viento. Los días con ozono de 80 ppb
#   o más tuvieron en promedio 89 °F y 6,2 mph de viento, contra
#   76 °F y 10,5 mph del resto.
# - La correlación Temp-Ozone dentro de cada mes es positiva en todos
#   los casos: mayo 0,55; junio 0,67; julio 0,72; agosto 0,60 y
#   septiembre 0,83. El signo se mantiene, pero la fuerza cambia y en
#   mayo y agosto es menor que la global (0,70).
# - Al mezclar meses, parte de la correlación global viene de la
#   diferencia entre meses fríos y calurosos (efecto estacional), y no
#   solo de la relación día a día. En septiembre la relación es más
#   fuerte porque hay días todavía muy calurosos al comienzo del mes y
#   días frescos al final.

# (b) PCA sobre las cuatro variables estandarizadas
# Estandarizamos (scale. = TRUE) porque las variables tienen unidades y
# varianzas muy distintas. Si no, Solar.R, que tiene números mucho más
# grandes, dominaría los componentes solo por su escala.
pca <- prcomp(limpia[num], scale. = TRUE)          # base limpia: el PCA no admite NA
print(summary(pca))
print(round(pca$rotation, 3))
plot(pca$x[, 1], pca$x[, 2], pch = 19, col = colores_mes[limpia$Mes],
     main = "PCA: PC1 vs. PC2", xlab = "PC1 (59,0 %)", ylab = "PC2 (22,4 %)")
abline(h = 0, v = 0, lty = 2, col = "gray60")
legend("topright", levels(limpia$Mes), col = colores_mes, pch = 19, bty = "n")
print(aggregate(round(pca$x[, 1:2], 2), list(Mes = limpia$Mes), mean))

# Interpretación (b):
# - PC1 explica el 59,0 % de la varianza y PC2 el 22,4 %. Juntos
#   explican el 81,4 %, así que dos componentes resumen bien las cuatro
#   variables.
# - Cargas de PC1: Ozone (0,589), Temp (0,553) y Solar.R (0,317) con
#   signo positivo, y Wind (-0,497) con signo negativo. PC1 se puede leer
#   como un índice de "días propicios para el ozono": calurosos,
#   soleados, con poco viento y ozono alto. (En otro equipo los signos
#   pueden salir invertidos; la interpretación es la misma.)
# - PC2 está dominado por Solar.R (0,898) y en menor medida Wind
#   (0,430): representa la radiación solar independiente del calor.
# - Los meses no forman grupos separados, pero sí se ordenan sobre PC1:
#   mayo tiene el promedio más bajo (-1,20) y julio (0,96) y agosto
#   (0,77) los más altos. Junio y septiembre quedan en medio.

# =====================================================================
# FASE 8. ANÁLISIS DE SENSIBILIDAD (EFECTO DE LOS FALTANTES)
# =====================================================================
cat("\n==== FASE 8. Sensibilidad ====\n")

# (a) Promedios con la base original (ignorando NA) vs. la base limpia
prom_original <- sapply(datos[num], mean, na.rm = TRUE)
prom_limpia <- sapply(limpia[num], mean)
sensibilidad <- data.frame(original = prom_original, limpia = prom_limpia,
                           dif_pct = 100 * (prom_limpia - prom_original) / prom_original)
print(round(sensibilidad, 2))

# Interpretación (a):
# - Las diferencias porcentuales son muy pequeñas: Ozone -0,07 %,
#   Solar.R -0,61 %, Wind -0,18 % y Temp -0,11 %.
# - Solar.R es la que más cambia, porque al limpiar se eliminan días que
#   sí tenían radiación pero no tenían ozono, y viceversa.
# - En conclusión, eliminar los faltantes no cambia los promedios
#   globales y las conclusiones se mantienen estables. Sin embargo, el
#   efecto sí se nota dentro de cada mes, sobre todo en junio (ver b).

# (b) ¿Los faltantes de Ozone se reparten de forma pareja entre meses?
tabla_na_mes <- table(Mes = datos$Mes, Ozone = ifelse(is.na(datos$Ozone), "NA", "valido"))
print(tabla_na_mes)
print(chisq.test(tabla_na_mes))
cat("Temperatura media en días sin ozono vs. con ozono:\n")
print(round(tapply(datos$Temp, ifelse(is.na(datos$Ozone), "sin ozono", "con ozono"), mean), 2))

# Interpretación (b):
# - Los faltantes no se reparten de forma pareja: junio concentra 21 de
#   los 37 (57 %), mientras que septiembre solo tiene 1.
# - La prueba chi-cuadrado da un valor p muy pequeño (4,5 x 10^-9), lo
#   que confirma que la presencia de faltantes depende del mes
#   (X2 = 44,75 con 4 grados de libertad).
# - Por lo tanto, los faltantes no parecen completamente aleatorios.
#   Posiblemente el medidor estuvo fuera de servicio buena parte de
#   junio. Un dato a favor es que la temperatura media es casi igual en
#   los días con y sin ozono (77,87 y 77,92 °F), así que los faltantes no
#   parecen depender del clima del día, sino del periodo.

# =====================================================================
# FASE 9. CONCLUSIONES
# =====================================================================
# 1. Variable objetivo: el ozono tiene una mediana de 31,5 ppb y una
#    media de 42,13 ppb, con asimetría positiva y un CV de 78,3 %, el
#    más alto de las cuatro variables. La mayoría de días tienen ozono
#    moderado, pero hay episodios con valores de hasta 168 ppb.
# 2. Estacionalidad: julio y agosto son los meses más calurosos
#    (83,9 y 84,0 °F en promedio) y tienen el ozono medio más alto
#    (59,1 y 60,0 ppb), más del doble que mayo (23,6 ppb).
# 3. Relaciones: el ozono aumenta con la temperatura (r = 0,70) y
#    disminuye con el viento (r = -0,60). La radiación solar tiene un
#    efecto positivo pero más débil (r = 0,35). La relación con la
#    temperatura es curva: el ozono se dispara por encima de 80 °F. En el
#    PCA, el primer componente (59 % de la varianza) resume esta
#    combinación de calor, sol y poco viento.
# 4. Atípicos: Ozone tiene 2 atípicos globales (135 y 168 ppb) que
#    coinciden con días de mucha radiación y muy poco viento, por lo que
#    los consideramos fenómenos reales y los conservamos.
# 5. Limpieza: eliminar las filas con NA quita el 27,45 % de los días,
#    pero los promedios globales cambian menos del 1 %. El problema es
#    que el 70 % de los datos de ozono de junio falta, así que las
#    comparaciones que involucran ese mes son poco confiables.
# Limitaciones: los datos corresponden a una sola ciudad y a un solo
# verano (1973); hay 153 días y casi la cuarta parte sin ozono; los
# faltantes no son aleatorios; y las correlaciones muestran asociación,
# no causalidad. Para generalizar se necesitarían datos de más años y
# más estaciones de medición.
