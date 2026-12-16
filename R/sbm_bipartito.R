# =============================================================================
# SBM bipartito (latent block model) sobre la red medio–actor (Fase C3)
# -----------------------------------------------------------------------------
# Sigue el procedimiento del capítulo de SBM del curso (blockmodels, ICL), con
# la variante bipartita membership_type = "LBM": medios y actores tienen sus
# propios bloques, y el modelo estima la intensidad entre cada bloque de medios
# y cada bloque de actores.
#
# Modelo principal
#   esperado : y_ij ~ Poisson( lambda_ql * e_ij^beta ), con e_ij = y_i. y_.j / y..
#              el conteo esperado si cada medio repartiera sus títulos como el
#              conjunto de medios. log(e_ij) entra como covariable, así que los
#              bloques agrupan desviaciones respecto del tamaño de medios y actores
#              con la verosimilitud de conteos (cada celda pesa según su volumen).
#
# Modelos de comparación (misma red)
#   bernoulli : B, mencionó o no                        -> línea base del curso
#   poisson   : Y, número de títulos                    -> intensidad sin corregir
#   residuos  : residuos de Pearson (y - e) / sqrt(e)    -> gaussiano
#   perfiles  : residuo / sqrt(y_i.) = (p_ij - c_j) / sqrt(c_j)
#               -> composición de la cobertura (gaussiano). Su varianza es mayor en
#                  los medios pequeños (aprox. (1 - c_j) / y_i.), por eso no es el
#                  modelo principal.
#
# Estabilidad (bootstrap): se remuestrean TÍTULOS dentro de cada medio (un título
# entra con todos sus actores, y cada medio conserva su número de títulos), se
# reconstruye Y y se vuelve a ajustar. Se compara cada partición con la original
# (ARI) y se registra el número de bloques elegido. Por tiempo, el bootstrap se
# hace con el modelo principal y con el de perfiles.
#
# Requisitos: install.packages("blockmodels")
# Resultado: datos/modelos/sbm_bipartito.rds
# =============================================================================

library(dplyr)
library(tidyr)
library(readr)
library(igraph)
library(blockmodels)

n_boot       <- 200
modelos_boot <- c("esperado", "perfiles")

# -----------------------------------------------------------------------------
# 1. Reconstruir los objetos del documento principal (Y, menciones)
# -----------------------------------------------------------------------------
source("R/cargar_datos.R", encoding = "UTF-8")   # datos del Rmd, sin las secciones de resultados

Y <- as.matrix(Y)
storage.mode(Y) <- "numeric"
cat("Red:", nrow(Y), "medios x", ncol(Y), "actores\n")

# Títulos de la red: una fila por (título, actor)
menciones_red <- menciones |>
  filter(actor %in% colnames(Y), medio %in% rownames(Y)) |>
  select(id, medio, actor)
stopifnot(sum(Y) == nrow(menciones_red))

# Entradas de cada modelo a partir de una matriz de conteos
matrices_entrada <- function(Y) {
  E <- outer(rowSums(Y), colSums(Y)) / sum(Y)
  R <- (Y - E) / sqrt(E)
  list(esperado  = list(adj = Y, covariables = list(log(E))),
       bernoulli = list(adj = (Y > 0) * 1),
       poisson   = list(adj = Y),
       residuos  = list(adj = R),
       perfiles  = list(adj = R / sqrt(rowSums(Y))))
}

constructor_de <- list(esperado  = BM_poisson_covariates,
                       bernoulli = BM_bernoulli,
                       poisson   = BM_poisson,
                       residuos  = BM_gaussian,
                       perfiles  = BM_gaussian)

# -----------------------------------------------------------------------------
# 2. Ajuste y resumen
# -----------------------------------------------------------------------------
explore_max <- 14   # número total máximo de bloques (medios + actores)

ajustar_lbm <- function(modelo, entrada) {
  argumentos <- list(membership_type = "LBM",
                     adj         = entrada$adj,
                     verbosity   = 0,
                     plotting    = "",
                     explore_min = 4,
                     explore_max = explore_max,
                     ncores      = 1)
  if (!is.null(entrada$covariables)) argumentos$covariates <- entrada$covariables
  ajuste <- do.call(constructor_de[[modelo]], argumentos)
  ajuste$estimate()

  icl <- ajuste$ICL
  Q   <- which.max(icl)                       # total de bloques (medios + actores)
  Z1  <- ajuste$memberships[[Q]]$Z1           # medios
  Z2  <- ajuste$memberships[[Q]]$Z2           # actores
  list(modelo         = modelo,
       icl            = icl,
       Q              = Q,
       en_borde       = Q == length(icl),
       Z_medios       = Z1,
       Z_actores      = Z2,
       bloque_medios  = max.col(Z1, ties.method = "first"),
       bloque_actores = max.col(Z2, ties.method = "first"),
       parametros     = ajuste$model_parameters[[Q]])
}

entradas <- matrices_entrada(Y)
modelos  <- names(entradas)

ajustes <- list()
for (m in modelos) {
  inicio <- Sys.time()
  ajustes[[m]] <- ajustar_lbm(m, entradas[[m]])
  cat("Ajustado", m, "en", format(round(Sys.time() - inicio, 1)), "\n")
}

resumen <- tibble(modelo          = modelos,
                  icl_max         = sapply(ajustes, function(a) max(a$icl, na.rm = TRUE)),
                  bloques_medios  = sapply(ajustes, function(a) ncol(a$Z_medios)),
                  bloques_actores = sapply(ajustes, function(a) ncol(a$Z_actores)),
                  en_borde        = sapply(ajustes, `[[`, "en_borde"))

options(pillar.sigfig = 4)
cat("\n== Bloques elegidos por ICL ==\n"); print(resumen)
if (any(resumen$en_borde)) {
  message("Algún modelo eligió el máximo explorado: conviene ampliar explore_max.")
}

# -----------------------------------------------------------------------------
# 3. Estabilidad por bootstrap de títulos dentro de cada medio
# -----------------------------------------------------------------------------
ari <- function(a, b) igraph::compare(a, b, method = "adjusted.rand")

# Proporción de réplicas en que cada par de vértices queda en el mismo bloque
co_asignacion <- function(lista_bloques) {
  Reduce(`+`, lapply(lista_bloques, function(b) outer(b, b, "=="))) / length(lista_bloques)
}

titulos <- menciones_red |> distinct(medio, id)

replica_Y <- function() {
  muestra <- titulos |>
    group_by(medio) |>
    slice_sample(prop = 1, replace = TRUE) |>
    ungroup() |>
    inner_join(menciones_red, by = c("medio", "id"), relationship = "many-to-many") |>
    count(medio, actor)
  Yb <- matrix(0, nrow(Y), ncol(Y), dimnames = dimnames(Y))
  Yb[cbind(muestra$medio, muestra$actor)] <- muestra$n
  Yb
}

set.seed(2026)
boot <- vector("list", n_boot)
inicio <- Sys.time()
for (b in seq_len(n_boot)) {
  eb <- matrices_entrada(replica_Y())
  boot[[b]] <- lapply(modelos_boot, function(m) {
    a <- ajustar_lbm(m, eb[[m]])
    list(bloque_medios = a$bloque_medios, bloque_actores = a$bloque_actores,
         bloques_medios = ncol(a$Z_medios), bloques_actores = ncol(a$Z_actores))
  }) |> setNames(modelos_boot)
  if (b == 1 || b %% 10 == 0) {
    transcurrido <- as.numeric(Sys.time() - inicio, units = "mins")
    cat(sprintf("  bootstrap %d de %d - %.1f min (faltan unos %.0f min)\n",
                b, n_boot, transcurrido, transcurrido / b * (n_boot - b)))
  }
}

estabilidad <- bind_rows(lapply(modelos_boot, function(m) {
  tibble(modelo      = m,
         replica     = seq_len(n_boot),
         bloques_medios  = sapply(boot, function(x) x[[m]]$bloques_medios),
         bloques_actores = sapply(boot, function(x) x[[m]]$bloques_actores),
         ari_medios  = sapply(boot, function(x) ari(x[[m]]$bloque_medios,  ajustes[[m]]$bloque_medios)),
         ari_actores = sapply(boot, function(x) ari(x[[m]]$bloque_actores, ajustes[[m]]$bloque_actores)))
}))

cat("\n== Estabilidad por bootstrap (", n_boot, "réplicas) ==\n")
estabilidad |>
  left_join(resumen |> select(modelo, q_medios = bloques_medios, q_actores = bloques_actores),
            by = "modelo") |>
  group_by(modelo) |>
  summarise(ari_medios_mediana  = median(ari_medios),
            ari_medios_p10      = quantile(ari_medios, 0.10),
            ari_actores_mediana = median(ari_actores),
            ari_actores_p10     = quantile(ari_actores, 0.10),
            mismo_n_bloques     = mean(bloques_medios == q_medios & bloques_actores == q_actores)) |>
  print(width = Inf)

cat("\n== Número de bloques elegido en las réplicas (medios x actores) ==\n")
estabilidad |>
  count(modelo, bloques = paste(bloques_medios, "x", bloques_actores)) |>
  group_by(modelo) |>
  mutate(proporcion = n / sum(n)) |>
  arrange(modelo, desc(n)) |>
  print(n = Inf)

# Estabilidad de cada vértice: proporción media de réplicas en que sigue en el
# mismo bloque que los vértices de su bloque original (1 = siempre con ellos).
# Se basa en pares de vértices, así que no depende de la numeración de los bloques.
estabilidad_vertice <- function(m, tipo) {
  bl <- ajustes[[m]][[paste0("bloque_", tipo)]]
  C  <- co_asignacion(lapply(boot, function(x) x[[m]][[paste0("bloque_", tipo)]]))
  sapply(seq_along(bl), function(i) {
    companeros <- setdiff(which(bl == bl[i]), i)
    if (length(companeros) == 0) NA_real_ else mean(C[i, companeros])
  })
}

# -----------------------------------------------------------------------------
# 4. Bloques de medios y de actores
# -----------------------------------------------------------------------------
actores_clasificacion <- read_csv("datos/actores_clasificacion.csv", show_col_types = FALSE)
medios_propiedad      <- read_csv("datos/medios_propiedad.csv",      show_col_types = FALSE)

bloques_medios <- tibble(medio = rownames(Y)) |>
  bind_cols(lapply(ajustes, function(a) a$bloque_medios) |> as_tibble()) |>
  mutate(prob_esperado  = apply(ajustes$esperado$Z_medios, 1, max),
         estab_esperado = estabilidad_vertice("esperado", "medios"),
         estab_perfiles = estabilidad_vertice("perfiles", "medios")) |>
  left_join(medios_propiedad |> select(medio, tipo_propietario, region), by = "medio") |>
  arrange(esperado, perfiles)

bloques_actores <- tibble(actor = colnames(Y)) |>
  bind_cols(lapply(ajustes, function(a) a$bloque_actores) |> as_tibble()) |>
  mutate(estab_esperado = estabilidad_vertice("esperado", "actores"),
         estab_perfiles = estabilidad_vertice("perfiles", "actores")) |>
  left_join(actores_clasificacion |> select(actor, apoyo_2v), by = "actor") |>
  arrange(esperado, perfiles)

cat("\n== Bloques de medios ==\n");  print(bloques_medios,  n = Inf, width = Inf)
cat("\n== Bloques de actores ==\n"); print(bloques_actores, n = Inf, width = Inf)

# Concordancia entre modelos
pares_modelos <- combn(modelos, 2, simplify = FALSE)
concordancia <- bind_rows(lapply(pares_modelos, function(p) {
  tibble(modelos     = paste(p, collapse = " vs "),
         ari_medios  = ari(ajustes[[p[1]]]$bloque_medios,  ajustes[[p[2]]]$bloque_medios),
         ari_actores = ari(ajustes[[p[1]]]$bloque_actores, ajustes[[p[2]]]$bloque_actores))
}))
cat("\n== Concordancia entre modelos (ARI) ==\n"); print(concordancia)

# Parámetros entre bloques (filas = bloques de medios, columnas = bloques de actores)
cat("\n== Parámetros entre bloques ==\n")
cat("Esperado (lambda: razón observado/esperado entre bloques; beta del log esperado):\n")
print(ajustes$esperado$parametros)
cat("Bernoulli (probabilidad de mención):\n"); print(round(ajustes$bernoulli$parametros$pi, 3))
cat("Poisson (títulos esperados):\n");        print(round(ajustes$poisson$parametros$lambda, 1))
cat("Residuos (residuo medio):\n");           print(round(ajustes$residuos$parametros$mu, 2))
cat("Perfiles (desviación media del perfil):\n"); print(round(ajustes$perfiles$parametros$mu, 3))

# -----------------------------------------------------------------------------
# 5. Guardar
# -----------------------------------------------------------------------------
dir.create("datos/modelos", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(ajustes = ajustes, resumen = resumen, estabilidad = estabilidad,
             bloques_medios = bloques_medios, bloques_actores = bloques_actores,
             concordancia = concordancia, n_boot = n_boot, modelos_boot = modelos_boot,
             explore_max = explore_max),
        "datos/modelos/sbm_bipartito.rds")
cat("\nGuardado en datos/modelos/sbm_bipartito.rds\n")
