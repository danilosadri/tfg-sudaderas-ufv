# Kappa_doble_codificacion.R
# Acuerdo entre la primera codificación de la auditoría piloto (C1, asistida con IA)
# y la segunda codificación ciega del autor (C2) en la submuestra de 6 prendas
# (una por marca, elegidas al azar con semilla 20261118).
# - Nivel_silueta (nominal): kappa de Cohen (1960).
# - Prom_max (ordinal 0-1-2): kappa ponderado con pesos lineales.
# Uso: Rscript Kappa_doble_codificacion.R
#   Busca el CSV en la carpeta actual o en ../2_Auditoria_piloto y guarda
#   Kappa_resultados.csv junto a él.

if (!isTRUE(l10n_info()[["UTF-8"]])) invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))

candidatos <- c("Doble_codificacion_completada.csv",
                file.path("..", "2_Auditoria_piloto", "Doble_codificacion_completada.csv"))
archivo <- candidatos[file.exists(candidatos)][1]
if (is.na(archivo)) stop("No se encuentra Doble_codificacion_completada.csv")
salida <- file.path(dirname(archivo), "Kappa_resultados.csv")

d <- read.csv2(archivo, fileEncoding = "UTF-8",
               stringsAsFactors = FALSE, check.names = FALSE,
               colClasses = "character")

kappa_cohen <- function(a, b, niveles, pesos = c("ninguno", "lineal")) {
  pesos <- match.arg(pesos)
  tab <- table(factor(a, levels = niveles), factor(b, levels = niveles),
               dnn = c("C1", "C2"))
  n <- sum(tab)
  k <- length(niveles)
  w <- if (pesos == "ninguno") diag(k) else
    1 - abs(outer(seq_len(k), seq_len(k), "-")) / (k - 1)
  po <- sum(w * tab) / n
  pe <- sum(w * outer(rowSums(tab), colSums(tab))) / n^2
  list(tabla = tab, n = n, acuerdo_observado = po, acuerdo_esperado = pe,
       kappa = (po - pe) / (1 - pe))
}

sil <- kappa_cohen(d$Nivel_silueta_C1, d$Nivel_silueta_C2,
                   c("Regular", "Relajada o boxy", "Oversized"))
pro <- kappa_cohen(d$Prom_max_C1, d$Prom_max_C2, c("0", "1", "2"),
                   pesos = "lineal")

cat("Silueta (kappa de Cohen)\n"); print(sil$tabla)
cat(sprintf("Acuerdo observado: %.3f | esperado: %.3f | kappa: %.3f\n\n",
            sil$acuerdo_observado, sil$acuerdo_esperado, sil$kappa))
cat("Prominencia máxima (kappa ponderado lineal)\n"); print(pro$tabla)
cat(sprintf("Acuerdo observado: %.3f | esperado: %.3f | kappa: %.3f\n",
            pro$acuerdo_observado, pro$acuerdo_esperado, pro$kappa))

res <- data.frame(
  Variable = c("Nivel_silueta", "Prom_max"),
  Medida = c("Kappa de Cohen", "Kappa ponderado (pesos lineales)"),
  n = c(sil$n, pro$n),
  Coincidencias = c(sum(d$Nivel_silueta_C1 == d$Nivel_silueta_C2),
                    sum(d$Prom_max_C1 == d$Prom_max_C2)),
  Acuerdo_observado = round(c(sil$acuerdo_observado, pro$acuerdo_observado), 3),
  Acuerdo_esperado = round(c(sil$acuerdo_esperado, pro$acuerdo_esperado), 3),
  Kappa = round(c(sil$kappa, pro$kappa), 3)
)
con <- file(salida, open = "w", encoding = "UTF-8")
cat("\ufeff", file = con)  # BOM para que Excel lea bien las tildes
write.csv2(res, con, row.names = FALSE)
close(con)
cat("\nResultados guardados en", salida, "\n")
