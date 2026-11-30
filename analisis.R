ruta_datos <- file.path("C:/Users/PC/Downloads/datos/practica.csv")
dir_salida <- "resultados"

if (!file.exists(ruta_datos)) {
  stop("No se encuentra '", ruta_datos, "'. Abra el proyecto en su raíz ",
       "(practica.Rproj) antes de ejecutar el script.")
}
if (!dir.exists(dir_salida)) dir.create(dir_salida, recursive = TRUE)

datos <- read.csv(ruta_datos, stringsAsFactors = FALSE, na.strings = c("NA", ""))

stopifnot("Columnas inesperadas" =
            identical(names(datos), c("id", "horas", "puntaje")))
stopifnot("id con faltantes"  = !anyNA(datos$id))
stopifnot("id duplicados"     = !anyDuplicated(datos$id))
stopifnot("horas/puntaje no numéricos" =
            is.numeric(datos$horas) && is.numeric(datos$puntaje))
stopifnot("horas < 0"           = all(datos$horas >= 0, na.rm = TRUE))
stopifnot("puntaje fuera de 0-20" =
            all(datos$puntaje >= 0 & datos$puntaje <= 20, na.rm = TRUE))

completos <- complete.cases(datos[, c("horas", "puntaje")])
analisis  <- datos[completos, ]
excluidos <- datos$id[!completos]

n_recibidos <- nrow(datos)
n_analizados <- nrow(analisis)
cat("Registros recibidos :", n_recibidos, "\n")
cat("Registros analizados:", n_analizados, "\n")
cat("Registro(s) excluido(s) por par incompleto:", paste(excluidos, collapse = ", "), "\n")

resumen <- data.frame(
  variable = c("horas", "puntaje"),
  n        = n_analizados,
  media    = c(mean(analisis$horas), mean(analisis$puntaje)),
  de       = c(sd(analisis$horas),   sd(analisis$puntaje))
)
write.csv(resumen, file.path(dir_salida, "resumen.csv"), row.names = FALSE)

png(file.path(dir_salida, "dispersion.png"), width = 800, height = 600, res = 120)
plot(analisis$horas, analisis$puntaje,
     pch = 19, col = "steelblue",
     xlab = "Horas semanales de práctica con R",
     ylab = "Puntaje en la evaluación (0-20)",
     main = "Horas de práctica vs. puntaje (n = 10)")
abline(lm(puntaje ~ horas, data = analisis), lty = 2)
dev.off()

alfa <- 0.05
ct <- cor.test(analisis$horas, analisis$puntaje,
               method = "pearson", alternative = "two.sided",
               conf.level = 1 - alfa)

decision <- if (ct$p.value < alfa) {
  "Se rechaza H0: hay evidencia de correlación lineal distinta de cero."
} else {
  "No se rechaza H0: no hay evidencia suficiente de correlación lineal."
}

lineas <- c(
  sprintf("n = %d", n_analizados),
  sprintf("r = %.4f", unname(ct$estimate)),
  sprintf("t = %.4f (gl = %d)", unname(ct$statistic), unname(ct$parameter)),
  sprintf("valor p = %.6g", ct$p.value),
  sprintf("IC 95%% para r = [%.4f; %.4f]", ct$conf.int[1], ct$conf.int[2]),
  sprintf("Decisión (alfa = %.2f): %s", alfa, decision),
  "",
  capture.output(print(ct))
)
writeLines(lineas, file.path(dir_salida, "correlacion.txt"))

writeLines(capture.output(sessionInfo()), file.path(dir_salida, "sesion.txt"))

cat("\n", paste(lineas[1:6], collapse = "\n "), "\n", sep = "")
cat("Archivos generados en '", dir_salida, "/':\n  ",
    paste(list.files(dir_salida), collapse = ", "), "\n", sep = "")
