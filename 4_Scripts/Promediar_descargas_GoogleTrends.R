# =============================================================================
# Promedia las tres descargas de Google Trends (apartado 4.2 del anteproyecto;
# Eichenauer et al., 2022). Cada descarga debe hacerse en un día distinto con
# las mismas tres consultas, periodo (2019-01 a 2026-10), región (España) y
# categoría (todas).
#
# Uso: deja en la misma carpeta los tres archivos
#   GoogleTrends_descarga1_AAAA-MM-DD.csv
#   GoogleTrends_descarga2_AAAA-MM-DD.csv
#   GoogleTrends_descarga3_AAAA-MM-DD.csv
# (mismo formato que la descarga 1) y ejecuta: Rscript Promediar_descargas_GoogleTrends.R
# Salida: GoogleTrends_promedio_3_descargas.csv
# =============================================================================
if (!isTRUE(l10n_info()[["UTF-8"]])) invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
archivos <- list.files(pattern = "^GoogleTrends_descarga[123]_.*\\.csv$")
if (length(archivos) != 3) stop("Se necesitan exactamente tres descargas; hay ", length(archivos))
d <- do.call(rbind, lapply(archivos, function(f)
  read.csv2(f, fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE, colClasses = "character")))
# Google Trends muestra "<1" para valores inferiores a 1: se imputa 0,5
d$Indice <- as.numeric(ifelse(d$Indice_0_100 == "<1", "0.5", d$Indice_0_100))
claves <- c("Consulta", "Termino", "Mes")
media <- aggregate(Indice ~ Consulta + Termino + Mes, data = d, FUN = mean)
de    <- aggregate(Indice ~ Consulta + Termino + Mes, data = d, FUN = sd)
n     <- aggregate(Indice ~ Consulta + Termino + Mes, data = d, FUN = length)
res <- data.frame(media[, claves],
                  Indice_medio = round(media$Indice, 2),
                  DE_entre_descargas = round(de$Indice, 2),
                  N_descargas = n$Indice)
res <- res[order(res$Consulta, res$Termino, res$Mes), ]
if (any(res$N_descargas != 3)) warning("Hay meses o términos que no aparecen en las tres descargas")
# Se escribe con BOM para que Excel lea bien las tildes
con <- file("GoogleTrends_promedio_3_descargas.csv", open = "w", encoding = "UTF-8")
cat("\ufeff", file = con)
write.csv2(res, con, row.names = FALSE)
close(con)
cat("Hecho:", nrow(res), "filas. Descargas:", paste(archivos, collapse = ", "), "\n")
