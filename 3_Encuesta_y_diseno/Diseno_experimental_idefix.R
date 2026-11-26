# =============================================================================
# TFG Business Analytics (UFV) - Diseño del experimento de elección discreta
# Sudaderas para hombres jóvenes residentes en España
#
# Genera un diseño D-eficiente bayesiano con idefix (Traets et al., 2020):
#   - 4 atributos: silueta (3), prominencia de marca (3), marca (4), precio (4)
#   - 24 conjuntos de elección en 3 bloques de 8 (cada encuestado ve un bloque)
#   - 2 alternativas por conjunto + opción de no compra
#   - 1 tarea común de validación (holdout), igual para todos
#   - Se excluyen las combinaciones marca-precio inverosímiles según la
#     auditoría piloto del 18/11/2026
#
# Versión 2 (provisional, 18/11/2026). El precio se codifica por niveles (dummy)
# en la búsqueda del diseño para que cada marca aparezca en todos sus niveles
# verosímiles y la marca ficticia en los cuatro; así el efecto de marca se puede
# comparar a igual precio sin depender solo de que el efecto del precio sea
# lineal. La estimación podrá usar el precio lineal o por niveles. Los priors se
# actualizarán con el piloto de la primera semana de enero de 2027
# (Johnson et al., 2013).
#
# Ejecución: Rscript Diseno_experimental_idefix.R
# Requisitos: R >= 4.3, idefix 1.1.0, MASS
# Salidas: Diseno_experimental_v2.csv, Diseno_experimental_v2_resumen.txt,
#          Diseno_experimental_v2.rds
# =============================================================================

suppressPackageStartupMessages({
  library(idefix)
  library(MASS)
})

if (!isTRUE(l10n_info()[["UTF-8"]])) invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
semilla <- 20261118
set.seed(semilla)

# -----------------------------------------------------------------------------
# 1. Atributos y niveles (el primer nivel de cada atributo categórico es la
#    referencia de la codificación dummy)
# -----------------------------------------------------------------------------
lvl.names <- list(
  silueta     = c("Regular", "Relajada o boxy", "Oversized"),
  prominencia = c("Sin logotipo", "Logotipo pequeño", "Gráfico grande de marca"),
  marca       = c("Marca nueva (ficticia)", "Nude Project", "Scuffers", "Pull&Bear"),
  precio      = c(35, 55, 75, 95)
)
lvls   <- c(3, 3, 4, 4)
coding <- c("D", "D", "D", "D")          # precio por niveles en la búsqueda del diseño

# -----------------------------------------------------------------------------
# 2. Conjunto de perfiles candidatos y exclusiones
#    Columnas: Var12 Var13 = silueta; Var22 Var23 = prominencia;
#              Var32 Var33 Var34 = Nude Project, Scuffers, Pull&Bear;
#              Var42 Var43 Var44 = precio 55, 75 y 95 EUR (35 EUR = referencia)
#
#    Regla de verosimilitud (auditoría piloto, precios regulares observados):
#    para cada marca real se admiten el nivel de precio más próximo a sus precios
#    observados y los niveles contiguos (un escalón de 20 EUR).
#      Nude Project 89-99 EUR    -> 75 y 95       (se excluyen 35 y 55)
#      Scuffers     79-82 EUR    -> 55, 75 y 95   (se excluye 35)
#      Pull&Bear    25,99-35,99  -> 35 y 55       (se excluyen 75 y 95)
#      Marca ficticia            -> todos los niveles
# -----------------------------------------------------------------------------
cand <- Profiles(lvls = lvls, coding = coding)
precio.cand <- c(35, 55, 75, 95)[1 + cand[, "Var42"] + 2 * cand[, "Var43"] + 3 * cand[, "Var44"]]
excluir <- (cand[, "Var32"] == 1 & precio.cand %in% c(35, 55)) |
           (cand[, "Var33"] == 1 & precio.cand %in% c(35)) |
           (cand[, "Var34"] == 1 & precio.cand %in% c(75, 95))
n.total <- nrow(cand)
cand <- cand[!excluir, ]

# -----------------------------------------------------------------------------
# 3. Priors (medias y desviaciones típicas)
#    Orden: ASC de no compra; silueta relajada, oversized; logotipo pequeño,
#    gráfico grande; Nude Project, Scuffers, Pull&Bear; precio 55, 75 y 95 EUR
#    (frente a 35 EUR). Equivalen a los de la versión 1: un precio lineal de
#    -0,03/EUR da -0,6, -1,2 y -1,8, y el ASC pasa de -2 a -0,95 porque la
#    referencia de precio es ahora 35 EUR (cuota de no compra del 20-25 %).
# -----------------------------------------------------------------------------
nombres.par <- c("ASC_no_compra", "Sil_relajada_boxy", "Sil_oversized",
                 "Prom_logo_pequeno", "Prom_grafico_grande",
                 "Marca_NudeProject", "Marca_Scuffers", "Marca_PullBear",
                 "Precio_55", "Precio_75", "Precio_95")
mu <- c(-0.95, 0.4, 0.3, 0.2, -0.1, 0.5, 0.5, 0.3, -0.6, -1.2, -1.8)
de <- c( 0.5,  0.3, 0.3, 0.3,  0.3, 0.3, 0.3, 0.3,  0.3,  0.3,  0.3)
n.draws <- 60
draws <- mvrnorm(n = n.draws, mu = mu, Sigma = diag(de^2))
par.draws <- list(matrix(draws[, 1], ncol = 1), draws[, -1])

# -----------------------------------------------------------------------------
# 4. Búsqueda del diseño (algoritmo de Fedorov modificado) con bloques
# -----------------------------------------------------------------------------
t0 <- Sys.time()
D <- Modfed(cand.set = cand, n.sets = 24, n.alts = 3,
            par.draws = par.draws, alt.cte = c(0, 0, 1), no.choice = TRUE,
            parallel = FALSE, n.start = 6, n.blocks = 3, blocking.iter = 50)
tiempo <- difftime(Sys.time(), t0, units = "mins")
best <- D$BestDesign
saveRDS(D, "Diseno_experimental_v2_modfed.rds")

# -----------------------------------------------------------------------------
# 5. Decodificación a etiquetas y tabla larga
#    (se decodifica directamente desde las columnas dummy y el precio)
# -----------------------------------------------------------------------------
des <- best$design
n.filas <- nrow(des)
conjunto <- rep(1:24, each = 3)
alt <- rep(1:3, times = 24)
silueta <- ifelse(des[, "Var12"] == 1, "Relajada o boxy",
                  ifelse(des[, "Var13"] == 1, "Oversized", "Regular"))
prominencia <- ifelse(des[, "Var22"] == 1, "Logotipo pequeño",
                      ifelse(des[, "Var23"] == 1, "Gráfico grande de marca", "Sin logotipo"))
marca <- ifelse(des[, "Var32"] == 1, "Nude Project",
                ifelse(des[, "Var33"] == 1, "Scuffers",
                       ifelse(des[, "Var34"] == 1, "Pull&Bear", "Marca nueva (ficticia)")))
precio <- as.character(c(35, 55, 75, 95)[1 + des[, "Var42"] + 2 * des[, "Var43"] + 3 * des[, "Var44"]])
es.nc <- alt == 3
silueta[es.nc] <- ""; prominencia[es.nc] <- ""; marca[es.nc] <- ""; precio[es.nc] <- ""

# Bloque de cada conjunto (las filas de no compra se llaman "no.choice")
bloque.de <- integer(24)
for (b in seq_along(best$Blocks)) {
  rn <- rownames(best$Blocks[[b]])
  rn <- rn[grepl("^set\\d+\\.alt", rn)]
  sets.b <- unique(as.integer(sub("^set(\\d+)\\..*", "\\1", rn)))
  bloque.de[sets.b] <- b
}
stopifnot(all(bloque.de %in% 1:3), all(table(bloque.de) == 8))
tarea.de <- integer(24)
for (b in 1:3) {
  s <- sort(which(bloque.de == b))
  tarea.de[s] <- seq_along(s)
}
prob <- best$probs                             # probabilidad media a priori

tab <- data.frame(
  Bloque = bloque.de[conjunto],
  Tarea = tarea.de[conjunto],
  Conjunto = conjunto,
  Alternativa = c("A", "B", "No compraría ninguna")[alt],
  Silueta = silueta, Prominencia = prominencia, Marca = marca, Precio_EUR = precio,
  Prob_a_priori = round(prob[cbind(conjunto, alt)], 3),
  stringsAsFactors = FALSE
)
tab <- tab[order(tab$Bloque, tab$Tarea, alt), ]
dec.tab <- data.frame(Silueta = silueta, Prominencia = prominencia,
                      Marca = marca, Precio_EUR = precio)[!es.nc, ]

# Tarea común de validación (holdout): igual para todos, en la posición 5
holdout <- data.frame(
  Bloque = "Todos", Tarea = "H (posición 5)", Conjunto = "H",
  Alternativa = c("A", "B", "No compraría ninguna"),
  Silueta = c("Oversized", "Relajada o boxy", ""),
  Prominencia = c("Logotipo pequeño", "Gráfico grande de marca", ""),
  Marca = c("Nude Project", "Pull&Bear", ""),
  Precio_EUR = c("75", "55", ""),
  Prob_a_priori = NA, stringsAsFactors = FALSE)
u.h <- c(mu[3] + mu[4] + mu[6] + mu[10],      # oversized, logo pequeño, Nude, 75 EUR
         mu[2] + mu[5] + mu[8] + mu[9],        # relajada, gráfico grande, Pull&Bear, 55 EUR
         mu[1])
holdout$Prob_a_priori <- round(exp(u.h) / sum(exp(u.h)), 3)

salida <- rbind(tab, holdout)
con <- file("Diseno_experimental_v2.csv", open = "w", encoding = "UTF-8")
cat("\ufeff", file = con)  # BOM para que Excel lea bien las tildes
write.csv2(salida, con, row.names = FALSE)
close(con)
saveRDS(list(D = D, cand = cand, mu = mu, de = de, draws = draws, semilla = semilla),
        "Diseno_experimental_v2.rds")

# -----------------------------------------------------------------------------
# 6. Resumen de calidad del diseño
# -----------------------------------------------------------------------------
sink("Diseno_experimental_v2_resumen.txt")
cat("DISEÑO DEL EXPERIMENTO DE ELECCIÓN - VERSIÓN 2 (provisional)\n")
cat("Generado:", format(Sys.time(), "%Y-%m-%d %H:%M"), "| semilla:", semilla,
    "| tiempo:", round(as.numeric(tiempo), 1), "min\n\n")
cat("Perfiles posibles:", n.total, "| excluidos por inverosímiles:", sum(excluir),
    "| candidatos:", nrow(cand), "\n")
cat("Conjuntos: 24 (3 bloques de 8) | alternativas: 2 + no compra | draws del prior:", n.draws, "\n\n")
cat("Priors (media; desviación típica):\n")
print(data.frame(parametro = nombres.par, media = mu, de = de), row.names = FALSE)
cat("\nDB-error:", round(best$DB.error, 4), " | AB-error:", round(best$AB.error, 4),
    " | % draws con error infinito:", best$inf.error, "\n")
cat("Ortogonalidad:", round(best$Orthogonality, 3), "\n")
cat("\nError típico esperado de cada parámetro para una réplica del diseño completo (24 conjuntos):\n")
se.tab <- data.frame(parametro = nombres.par, SD = round(best$SD, 3),
                     EE_N250 = round(best$SD / sqrt(250 / 3), 4),
                     t_prior_N250 = round(mu / (best$SD / sqrt(250 / 3)), 1))
print(se.tab, row.names = FALSE)
cat("Cada encuestado responde un bloque de 8 conjuntos, así que con N encuestados el diseño\n")
cat("completo se replica N/3 veces: EE = SD / sqrt(N/3). Con N = 250, sqrt(250/3) = 9,13.\n")
cat("t_prior_N250 = media del prior / EE (orientativo: supone que el prior es correcto).\n")
cat("\nFrecuencia de niveles en el diseño (alternativas A y B):\n")
print(lapply(dec.tab, table))
cat("\nFrecuencia de niveles por bloque:\n")
for (b in 1:3) {
  cat("Bloque", b, "\n")
  sub.b <- tab[tab$Bloque == b & tab$Alternativa != "No compraría ninguna", ]
  print(lapply(sub.b[, c("Silueta", "Prominencia", "Marca", "Precio_EUR")], table))
}
cat("\nProbabilidades a priori por conjunto (A, B, no compra):\n")
pp <- round(prob, 2); colnames(pp) <- c("A", "B", "No compra")
print(cbind(Conjunto = 1:24, Bloque = bloque.de, pp))
cat("\nConjuntos con una alternativa casi dominante (prob. > 0,85):",
    sum(apply(prob, 1, max) > 0.85), "\n")
cat("Cuota media de no compra a priori:", round(mean(prob[, 3]), 3), "\n")
cat("\nCombinaciones marca-precio presentes en el diseño:\n")
print(table(dec.tab$Marca, dec.tab$Precio_EUR))
cat("\nEvaluación con el modelo de estimación de precio lineal (priors de la versión 1:\n")
cat("ASC -2, precio -0,03/EUR; resto igual), con 200 extracciones del prior:\n")
set.seed(semilla + 1)
mu.lin <- c(-2.0, 0.4, 0.3, 0.2, -0.1, 0.5, 0.5, 0.3, -0.03)
de.lin <- c( 0.5, 0.3, 0.3, 0.3,  0.3, 0.3, 0.3, 0.3,  0.01)
dr.lin <- mvrnorm(n = 200, mu = mu.lin, Sigma = diag(de.lin^2))
des.lin <- cbind(des[, c("alt3.cte", "Var12", "Var13", "Var22", "Var23", "Var32", "Var33", "Var34")],
                 Var4 = ifelse(alt == 3, 0, as.numeric(precio.num <- c(35, 55, 75, 95)[1 + des[, "Var42"] + 2 * des[, "Var43"] + 3 * des[, "Var44"]])))
db.lin <- DBerr(par.draws = dr.lin, des = des.lin, n.alts = 3)
cat("DB-error con precio lineal:", round(db.lin, 4), "\n")
if (file.exists("Diseno_experimental_v1.rds")) {
  v1 <- readRDS("Diseno_experimental_v1.rds")$D$BestDesign$design
  cat("DB-error de la versión 1 con las mismas extracciones:",
      round(DBerr(par.draws = dr.lin, des = v1, n.alts = 3), 4), "\n")
}
cat("\n")
print(sessionInfo())
sink()

cat("Hecho. DB-error =", round(best$DB.error, 4), "| tiempo =", round(as.numeric(tiempo), 1), "min\n")
