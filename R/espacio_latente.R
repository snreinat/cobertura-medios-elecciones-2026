# =============================================================================
# Modelo de espacio latente bipartito (Fase C4)
# -----------------------------------------------------------------------------
# Sigue el capítulo de modelos de espacio latente del curso (latentnet::ergmm,
# modelo de distancia euclidiana, d = 2, MCMC, ESS, Procrustes, bondad de ajuste).
#
# Modelo para los conteos de títulos (familia Poisson):
#   y_ij ~ Poisson(lambda_ij)
#   log(lambda_ij) = mu + delta_i + gamma_j - || u_i - v_j ||
#   - delta_i : sociabilidad del medio i (cuánto publica)
#   - gamma_j : sociabilidad del actor j (cuánta cobertura recibe)
#   - u_i, v_j: posiciones latentes en el plano
# Los efectos de sociabilidad absorben el tamaño, así que la distancia refleja
# la preferencia: un medio queda cerca de los actores que cubre más de lo que
# predicen su volumen y la popularidad del actor.
#
# Cantidad que se interpreta: para cada medio m y cada muestra t de la cadena,
#   Delta_m(t) = d(m, De la Espriella) - d(m, Cepeda)
# centrada en cada muestra: Delta_m(t) - promedio de Delta sobre los 28 medios.
# El centrado elimina el desplazamiento común de todos los medios (que aparece
# cuando la cadena aleja o acerca a un finalista de toda la nube de medios y lo
# compensa con su sociabilidad) y deja la posición relativa de cada medio.
# Positiva = el medio está relativamente más cerca de Cepeda que los demás.
#
# Convergencia: tres cadenas (semillas 2026, 2027 y 2028); ESS y R-hat de
# Gelman–Rubin de la diferencia centrada de cada medio.
# Asociación con el tono: distribución de la correlación de Spearman entre la
# diferencia centrada y el índice de favorabilidad F, combinando muestras de las
# cadenas con réplicas bootstrap de F (datos/tono/indice_bootstrap.rds).
#
# reajustar <- FALSE reutiliza el ajuste principal ya guardado si corresponde a la
# matriz Y actual. Las cadenas 2027 y 2028 se ajustan de nuevo (unos 8 minutos
# cada una) porque antes no se guardaron sus muestras.
#
# Requisitos: install.packages(c("latentnet", "coda"))
# Resultado: datos/modelos/espacio_latente.rds
# =============================================================================

reajustar      <- FALSE
semillas_extra <- c(2027, 2028)

library(dplyr)
library(tidyr)
library(readr)
library(igraph)
library(network)
library(latentnet)
library(coda)

archivo <- "datos/modelos/espacio_latente.rds"
set.seed(2026)

# -----------------------------------------------------------------------------
# 1. Datos
# -----------------------------------------------------------------------------
source("R/cargar_datos.R", encoding = "UTF-8")   # datos del Rmd, sin las secciones de resultados

Y <- as.matrix(Y)
storage.mode(Y) <- "numeric"
n_medios  <- nrow(Y)
n_actores <- ncol(Y)

# Red bipartita valorada: los medios son el primer modo y los actores el segundo
red <- network(Y, matrix.type = "bipartite", directed = FALSE,
               ignore.eval = FALSE, names.eval = "titulos")
cat("Red:", n_medios, "medios x", n_actores, "actores;",
    network.edgecount(red), "aristas con al menos un título\n")

# -----------------------------------------------------------------------------
# 2. Ajuste
# -----------------------------------------------------------------------------
# Cadena más larga y más espaciada que la del curso (100.000 / 10 / 50.000): con esta red
# la cadena se mueve lentamente entre configuraciones parecidas del mapa.
control_mcmc <- ergmm.control(burnin = 200000, interval = 50, sample.size = 20000)

ajustar <- function(semilla) {
  ergmm(red ~ euclidean(d = 2, G = 0) + rsociality,
        response = "titulos", family = "Poisson",
        seed = semilla, control = control_mcmc)
}

guardado <- if (file.exists(archivo)) readRDS(archivo) else NULL
reutilizar <- !reajustar && !is.null(guardado) &&
  identical(dimnames(guardado$esperado), dimnames(Y))

if (reutilizar) {
  cat("Se reutiliza el ajuste principal guardado (semilla 2026).\n")
  fit <- guardado$fit
} else {
  inicio <- Sys.time()
  fit <- ajustar(2026)
  cat("Tiempo de ajuste:", format(round(Sys.time() - inicio, 1)), "\n")
}
rm(guardado)

print(summary(fit))

# -----------------------------------------------------------------------------
# 3. Distancias en cada muestra de la cadena
# -----------------------------------------------------------------------------
# Para no ocupar demasiada memoria se usan 5000 muestras igualmente espaciadas
muestras_idx <- function(fit) {
  n <- dim(fit$sample$Z)[1]
  unique(round(seq(1, n, length.out = min(5000, n))))
}

# Arreglo muestras x medios x actores con la distancia de cada medio a cada actor
distancias_muestras <- function(fit, idx) {
  Z <- fit$sample$Z[idx, , , drop = FALSE]
  D <- array(NA_real_, c(length(idx), n_medios, n_actores))
  for (j in seq_len(n_actores)) {
    D[, , j] <- sqrt((Z[, seq_len(n_medios), 1] - Z[, n_medios + j, 1])^2 +
                     (Z[, seq_len(n_medios), 2] - Z[, n_medios + j, 2])^2)
  }
  D
}

j_cepeda    <- match("Iván Cepeda", colnames(Y))
j_espriella <- match("Abelardo de la Espriella", colnames(Y))
stopifnot(!is.na(j_cepeda), !is.na(j_espriella))

# Diferencia centrada (muestras x medios)
delta_centrada <- function(D) {
  dif <- D[, , j_espriella] - D[, , j_cepeda]
  colnames(dif) <- rownames(Y)
  dif - rowMeans(dif)
}

idx <- muestras_idx(fit)
D   <- distancias_muestras(fit, idx)
cadenas <- list(s2026 = delta_centrada(D))
dif_sin_centrar <- list(s2026 = colMeans(D[, , j_espriella] - D[, , j_cepeda]))

# -----------------------------------------------------------------------------
# 4. Cadenas adicionales
# -----------------------------------------------------------------------------
for (s in semillas_extra) {
  inicio <- Sys.time()
  fit_s <- ajustar(s)
  D_s   <- distancias_muestras(fit_s, muestras_idx(fit_s))
  cadenas[[paste0("s", s)]] <- delta_centrada(D_s)
  dif_sin_centrar[[paste0("s", s)]] <- colMeans(D_s[, , j_espriella] - D_s[, , j_cepeda])
  cat("Cadena", s, "ajustada en", format(round(Sys.time() - inicio, 1)), "\n")
  rm(fit_s, D_s); gc(verbose = FALSE)
}

# -----------------------------------------------------------------------------
# 5. Convergencia
# -----------------------------------------------------------------------------
cat("\n== Tamaño efectivo de muestra (cadena principal) ==\n")
print(round(effectiveSize(mcmc(cbind(mu  = fit$sample$beta[, 1],
                                     lpY = fit$sample$lpY)))))

ess_dist <- apply(D, c(2, 3), function(x) effectiveSize(mcmc(x)))
cat("ESS de las", length(ess_dist), "distancias medio–actor (resumen):\n")
print(round(summary(as.vector(ess_dist))))

ess_dif_sin_centrar <- apply(D[, , j_espriella] - D[, , j_cepeda], 2,
                             function(x) effectiveSize(mcmc(x)))

# Diferencia centrada: ESS sumado en las tres cadenas y R-hat de Gelman–Rubin
convergencia <- tibble(
  medio = rownames(Y),
  ess_sin_centrar = round(ess_dif_sin_centrar),
  ess = sapply(rownames(Y), function(m) {
    round(sum(sapply(cadenas, function(ch) effectiveSize(mcmc(ch[, m])))))
  }),
  rhat = sapply(rownames(Y), function(m) {
    gelman.diag(mcmc.list(lapply(cadenas, function(ch) mcmc(ch[, m]))),
                autoburnin = FALSE)$psrf[1, 1]
  })
)
cat("\n== Diferencia centrada: ESS (tres cadenas) y R-hat ==\n")
cat("ESS de la diferencia SIN centrar (cadena principal):\n"); print(round(summary(ess_dif_sin_centrar)))
cat("ESS de la diferencia centrada (suma de las tres cadenas):\n"); print(summary(convergencia$ess))
cat("R-hat de la diferencia centrada:\n"); print(round(summary(convergencia$rhat), 3))

# -----------------------------------------------------------------------------
# 6. Posiciones (MKL) y cercanía relativa a los finalistas
# -----------------------------------------------------------------------------
Z_hat <- fit$mkl$Z
soc   <- fit$mkl$sociality

posiciones <- tibble(
  nombre = c(rownames(Y), colnames(Y)),
  tipo   = rep(c("Medio", "Actor"), c(n_medios, n_actores)),
  x = Z_hat[, 1], y = Z_hat[, 2],
  sociabilidad = soc
)

distancias <- t(apply(D, c(2, 3), mean))                      # actores x medios
dimnames(distancias) <- list(colnames(Y), rownames(Y))

todas <- do.call(rbind, cadenas)                              # muestras de las 3 cadenas
rangos <- t(apply(-todas, 1, rank))                           # 1 = más cerca de Cepeda

cercania <- tibble(
  medio   = rownames(Y),
  dif     = colMeans(todas),
  dif_inf = apply(todas, 2, quantile, 0.025),
  dif_sup = apply(todas, 2, quantile, 0.975),
  rango   = colMeans(rangos),
  rango_inf = apply(rangos, 2, quantile, 0.025),
  rango_sup = apply(rangos, 2, quantile, 0.975)
) |>
  left_join(convergencia, by = "medio") |>
  arrange(desc(dif))

cat("\n== Cercanía relativa a Cepeda (diferencia centrada, tres cadenas) ==\n")
print(cercania, n = Inf, width = Inf)

# -----------------------------------------------------------------------------
# 7. Bondad de ajuste
# -----------------------------------------------------------------------------
# (a) Media posterior de lambda_ij: lambda se calcula en cada muestra y se promedia
beta_s <- fit$sample$beta[idx, 1]
soc_s  <- fit$sample$sociality[idx, , drop = FALSE]
lambda <- D
for (j in seq_len(n_actores)) {
  lambda[, , j] <- exp(beta_s + soc_s[, seq_len(n_medios)] + soc_s[, n_medios + j] - D[, , j])
}
esperado <- apply(lambda, c(2, 3), mean)
dimnames(esperado) <- dimnames(Y)

# (b) Estimador MKL: la configuración del mapa
D_mkl <- as.matrix(dist(Z_hat))[seq_len(n_medios), n_medios + seq_len(n_actores)]
esperado_mkl <- exp(fit$mkl$beta[1] +
                    outer(soc[seq_len(n_medios)], soc[n_medios + seq_len(n_actores)], "+") - D_mkl)
dimnames(esperado_mkl) <- dimnames(Y)

E_ind <- outer(rowSums(Y), colSums(Y)) / sum(Y)
chi2  <- function(E) sum((Y - E)^2 / E)

# Grados de libertad aproximados: celdas - parámetros
# (posiciones 2(n_m + n_a) - 3 por rotación y traslación, sociabilidades, intercepto)
n_par_lsm <- 2 * (n_medios + n_actores) - 3 + (n_medios + n_actores) + 1
n_par_ind <- (n_medios - 1) + (n_actores - 1) + 1
gl_lsm <- length(Y) - n_par_lsm
gl_ind <- length(Y) - n_par_ind

# (c) Chequeo predictivo posterior: se simulan redes con lambda de 1000 muestras y se
#     comparan estadísticos con los observados (valor p predictivo = proporción de
#     réplicas con estadístico mayor o igual que el observado)
k_ppc <- sample(dim(lambda)[1], min(1000, dim(lambda)[1]))
ppc <- bind_rows(lapply(k_ppc, function(t) {
  lam  <- lambda[t, , ]
  Yrep <- matrix(rpois(length(lam), lam), nrow(lam))
  tibble(ceros_rep = sum(Yrep == 0), ceros_obs = sum(Y == 0),
         max_rep = max(Yrep), max_obs = max(Y),
         chi2_rep = sum((Yrep - lam)^2 / lam), chi2_obs = sum((Y - lam)^2 / lam))
}))
ppc_resumen <- tibble(
  estadistico = c("Celdas en cero", "Conteo máximo", "Discrepancia de Pearson"),
  observado   = c(sum(Y == 0), max(Y), median(ppc$chi2_obs)),
  replicas_mediana = c(median(ppc$ceros_rep), median(ppc$max_rep), median(ppc$chi2_rep)),
  replicas_inf = c(quantile(ppc$ceros_rep, 0.025), quantile(ppc$max_rep, 0.025), quantile(ppc$chi2_rep, 0.025)),
  replicas_sup = c(quantile(ppc$ceros_rep, 0.975), quantile(ppc$max_rep, 0.975), quantile(ppc$chi2_rep, 0.975)),
  p_predictivo = c(mean(ppc$ceros_rep >= ppc$ceros_obs), mean(ppc$max_rep >= ppc$max_obs),
                   mean(ppc$chi2_rep >= ppc$chi2_obs))
)

bondad <- tibble(
  modelo = c("Independencia", "Espacio latente (media posterior)", "Espacio latente (MKL)"),
  chi2   = c(chi2(E_ind), chi2(esperado), chi2(esperado_mkl)),
  gl     = c(gl_ind, gl_lsm, gl_lsm)
) |> mutate(chi2_gl = chi2 / gl)

cat("\n== Bondad de ajuste ==\n"); print(bondad)
cat("\n== Chequeo predictivo posterior ==\n"); print(ppc_resumen, width = Inf)

# -----------------------------------------------------------------------------
# 8. Asociación con el índice de favorabilidad, con la incertidumbre de ambos
# -----------------------------------------------------------------------------
asociacion <- NULL
if (file.exists("datos/tono/indice_bootstrap.rds")) {
  F_rep <- readRDS("datos/tono/indice_bootstrap.rds")
  if (is.list(F_rep)) F_rep <- F_rep$articulos   # versión con varias fuentes de réplicas
  stopifnot(all(rownames(Y) %in% colnames(F_rep)))
  F_rep <- F_rep[, rownames(Y)]
  n_comb <- 5000
  rho <- sapply(seq_len(n_comb), function(k) {
    cor(todas[sample(nrow(todas), 1), ], F_rep[sample(nrow(F_rep), 1), ],
        method = "spearman")
  })
  asociacion <- tibble(rho_mediana = median(rho),
                       rho_inf = quantile(rho, 0.025), rho_sup = quantile(rho, 0.975),
                       prop_negativa = mean(rho < 0))
  cat("\n== Correlación de Spearman entre cercanía relativa a Cepeda y F ==\n")
  cat("(combina muestras de las tres cadenas con réplicas bootstrap de F)\n")
  print(asociacion)
} else {
  message("No se encontró datos/tono/indice_bootstrap.rds: corra antes R/tono_indice.R.")
}

# -----------------------------------------------------------------------------
# 9. Guardar
# -----------------------------------------------------------------------------
dir.create("datos/modelos", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(fit = fit, posiciones = posiciones, distancias = distancias,
             cercania = cercania, cadenas = cadenas,
             dif_sin_centrar = as_tibble(dif_sin_centrar) |> mutate(medio = rownames(Y), .before = 1),
             esperado = esperado, esperado_mkl = esperado_mkl,
             bondad = bondad, ppc = ppc_resumen, asociacion = asociacion,
             ess_dist = ess_dist),
        archivo)
cat("\nGuardado.\n")
