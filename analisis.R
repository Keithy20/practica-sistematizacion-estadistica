datos <- read.csv("datos/practica.csv", na.strings = "NA")

if (!all(c("identificacion", "horas", "puntaje") %in% names(datos))) stop("Faltan columnas requeridas")
if (anyDuplicated(datos$identificacion)) stop("Hay identificadores duplicados")
if (any(datos$horas < 0, na.rm = TRUE)) stop("Horas no pueden ser negativas")
if (any(datos$puntaje < 0 | datos$puntaje > 20, na.rm = TRUE)) stop("Puntajes fuera del rango 0-20")

datos$identificacion.[complete.cases(datos[, c("horas", "puntaje")]), ]
cat("Registros recibidos:", nrow(datos), "\n")
cat("Registros analizados:", nrow(completos), "\n")
cat("Registro excluido:", paste(datos$id[!complete.cases(datos[, c("horas", "puntaje")])], collapse = ", "), "\n")

resumen <- data.frame(
  variable = c("horas", "puntaje"),
  media = c(mean(completos$horas), mean(completos$puntaje)),
  desviacion_estandar = c(sd(completos$horas), sd(completos$puntaje))
)

if (!dir.exists("resultados")) dir.create("resultados")
write.csv(resumen, "resultados/resumen.csv", row.names = FALSE)

png("resultados/dispersion.png", width = 900, height = 700)
plot(completos$horas, completos$puntaje,
     xlab = "Horas semanales de práctica con R",
     ylab = "Puntaje de evaluación (sobre 20)",
     main = "Horas de práctica y puntaje", pch = 19)
dev.off()

prueba <- cor.test(completos$horas, completos$puntaje,
                   method = "pearson", alternative = "two.sided")

capture.output({
  cat("Correlación de Pearson\n")
  cat("n =", nrow(completos), "\n")
  cat("r =", unname(prueba$estimate), "\n")
  cat("p =", prueba$p.value, "\n")
  cat("IC 95% =", prueba$conf.int, "\n")
  cat("Decisión:", ifelse(prueba$p.value < 0.05, "Rechazar H0", "No rechazar H0"), "\n")
}, file = "resultados/correlacion.txt")

capture.output(sessionInfo(), file = "resultados/sesion.txt")

print(resumen)
print(prueba)
