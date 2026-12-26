#' Incertidumbre y sensibilidad del HLI v1.
#'
#' No modifica el HLI publicado. Solo lee data/processed/ y escribe en
#' outputs/tables/sens_*.csv y outputs/figures/15_*.png y 16_*.png.
#'
#' Bloques:
#'   A. Control: reproduce el HLI, el ranking y la correlación con la renta.
#'   B. Decisiones de diseño: una a una, todas a la vez (Monte Carlo) y
#'      reparto de la varianza del ranking entre ellas (índices de Sobol).
#'   C. Ruido de datos: recuentos de POIs y huecos de OSM por distrito.
#'   D. Titular HLI ↔ renta.
#'   E. Validez: peso efectivo de cada componente, PCA y cociente de comida.
#'
#' Referencias: OECD/JRC (2008), Handbook on Constructing Composite
#' Indicators, paso 7; Saltelli et al. (2010) para los estimadores de Sobol.
#'
#' Ejecutar desde la raíz del repo, después de R/16. Tarda pocos minutos.

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(ggplot2)
  library(ggrepel)
})

source("R/utils.R")

SEMILLA <- as.integer(Sys.getenv("HLI_SENS_SEED", "20261221"))
SALIDA  <- Sys.getenv("HLI_SENS_OUT", "outputs")
N_SOBOL <- 8192L    # filas de las matrices A y B (Monte Carlo = 2 x N_SOBOL)
N_RUIDO <- 2000L    # simulaciones de ruido en los datos
N_BOOT  <- 10000L   # remuestreos para el intervalo de la correlación

dir_tab <- file.path(SALIDA, "tables")
dir_fig <- file.path(SALIDA, "figures")
dir.create(dir_tab, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_fig, recursive = TRUE, showWarnings = FALSE)

guardar <- function(df, nombre) {
  write.csv(df, file.path(dir_tab, nombre), row.names = FALSE,
            fileEncoding = "UTF-8")
}

# 0. Datos ---------------------------------------------------------------------

hli <- st_read("data/processed/hli_barrios.gpkg", quiet = TRUE) |>
  st_transform(CRS_METRICO)
n     <- nrow(hli)
renta <- hli$renta_neta_persona
stopifnot(n == 131, !anyNA(renta), !anyNA(hli$acc_5min),
          !anyDuplicated(hli$COD_DISBAR))

leer <- function(nombre) {
  st_read(sprintf("data/processed/osm_%s.gpkg", nombre), quiet = TRUE) |>
    st_transform(CRS_METRICO)
}
comida  <- leer("comida_saludable")
deporte <- leer("gimnasios")
rapida  <- leer("fast_food")
parques <- leer("parques")

contar <- function(pois) lengths(st_intersects(hli, pois))   # igual que R/07
n_com <- contar(comida)
n_dep <- contar(deporte)
n_rap <- contar(rapida)
n_dep_sin <- contar(deporte[deporte$tipo != "fitness_station", ])
stopifnot(all(n_com == hli$n_comida), all(n_dep == hli$n_deporte),
          all(n_rap == hli$n_fastfood))

pct_cubierta <- function(poligonos) {
  union <- st_union(st_geometry(poligonos))
  corte <- suppressWarnings(st_intersection(hli["COD_DISBAR"], union))
  m2    <- tapply(as.numeric(st_area(corte)), corte$COD_DISBAR, sum)
  out   <- as.numeric(m2[as.character(hli$COD_DISBAR)])
  out[is.na(out)] <- 0
  100 * out / (hli$area_km2 * 1e6)
}
par_01ha <- pct_cubierta(parques)
par_1ha  <- pct_cubierta(parques[parques$area_m2 >= 1e4, ])
stopifnot(max(abs(par_01ha - hli$pct_parques)) < 1e-6)

# Kilómetros de calle por barrio: denominador alternativo a la superficie,
# que en barrios como El Pardo es sobre todo suelo sin edificar. Cada tramo
# se asigna al barrio donde cae su centroide.
TIPOS_CALLE <- c("residential", "living_street", "pedestrian", "primary",
                 "secondary", "tertiary", "unclassified")
calles <- st_read("data/processed/red_calles_madrid.gpkg", quiet = TRUE)
calles <- calles[calles$highway %in% TIPOS_CALLE, ] |> st_transform(CRS_METRICO)
dentro <- st_intersects(suppressWarnings(st_centroid(st_geometry(calles))),
                        st_geometry(hli))
barrio_tramo <- vapply(dentro, function(i) if (length(i)) i[1] else NA_integer_,
                       integer(1))
km_calle <- as.numeric(tapply(as.numeric(st_length(calles)) / 1000,
                              factor(barrio_tramo, levels = seq_len(n)), sum))
stopifnot(!anyNA(km_calle), all(km_calle > 0))

# 1. Piezas del índice ---------------------------------------------------------

robusta <- function(x, lo, hi) {
  q <- quantile(x, c(lo, hi), names = FALSE)
  if (q[2] == q[1]) return(rep(0, length(x)))
  pmin(pmax((x - q[1]) / (q[2] - q[1]), 0), 1)
}

NORMAS <- list(
  "percentiles 5-95"  = function(x) robusta(x, 0.05, 0.95),   # base
  "percentiles 1-99"  = function(x) robusta(x, 0.01, 0.99),
  "percentiles 10-90" = function(x) robusta(x, 0.10, 0.90),
  "min-max"           = function(x) (x - min(x)) / (max(x) - min(x)),
  "z-score"           = function(x) (x - mean(x)) / sd(x),
  "ranks"             = function(x) (rank(x) - 1) / (length(x) - 1)
)
AGREGA <- c("arithmetic mean", "geometric mean, floor 0.01",
            "geometric mean, floor 0.1", "weighted ranks (Borda)")
PARQUE <- list("park cover, parks >= 0.1 ha"      = par_01ha,          # base
               "park cover, parks >= 1 ha"        = par_1ha,
               "5-min walk access, parks >= 1 ha" = hli$acc_5min)
DEPORTE <- list("all sport facilities"      = n_dep,                   # base
                "no outdoor fitness points" = n_dep_sin)
DENOM <- list("per km2 of area"  = hli$area_km2,                       # base
              "per km of street" = km_calle)

matriz_z <- function(norma, parque, dep, den) {
  f <- NORMAS[[norma]]
  d <- DENOM[[den]]
  cbind(comida   = f(n_com / d),
        deporte  = f(DEPORTE[[dep]] / d),
        parques  = f(PARQUE[[parque]]),
        fastfood = 1 - f(n_rap / d))          # invertido
}

puntuar <- function(Z, w, agr) {
  if (agr == "arithmetic mean") return(drop(Z %*% w))
  if (agr == "weighted ranks (Borda)") return(drop(apply(Z, 2, rank) %*% w))
  # La media geométrica no admite ceros (28 barrios sin comida saludable):
  # cada componente se reescala a [suelo, 1].
  suelo <- if (agr == "geometric mean, floor 0.01") 0.01 else 0.1
  R <- apply(Z, 2, function(z) suelo + (1 - suelo) * (z - min(z)) / (max(z) - min(z)))
  exp(drop(log(R) %*% w))
}

posiciones <- function(s) rank(-signif(s, 12), ties.method = "min")

# 1 = bajo HLI y renta baja, 2 = alto y baja, 3 = bajo y alta, 4 = alto y alta
cuadrante <- function(s) {
  1L + as.integer(s >= median(s)) + 2L * as.integer(renta >= median(renta))
}

# A. Control -------------------------------------------------------------------

W_BASE <- unname(PESOS_HLI[c("comida", "deporte", "parques", "fastfood")])
Z_base <- matriz_z(names(NORMAS)[1], names(PARQUE)[1], names(DEPORTE)[1],
                   names(DENOM)[1])
s_base <- puntuar(Z_base, W_BASE, AGREGA[1])
r_base <- posiciones(s_base)
q_base <- cuadrante(s_base)

stopifnot(max(abs(s_base - hli$HLI)) < 1e-12, all(r_base == hli$ranking))
cat("A. HLI y ranking reproducidos.\n")
# SENSITIVITY.md describe los datos de abril de 2026 (r = -0,263 y cuadrantes
# 29/36/36/30). Con datos nuevos el script sigue, pero la nota queda vieja.
if (round(cor(s_base, renta), 3) != -0.263 ||
    !identical(as.integer(tabulate(q_base, 4)), c(29L, 36L, 36L, 30L))) {
  warning("Los datos han cambiado desde SENSITIVITY.md: revisa sus cifras.")
}

# B1. Una decisión cada vez ----------------------------------------------------

top10    <- function(r) which(r <= 10)
bottom10 <- function(r) which(r >= n - 9)

comparar <- function(s, decision, alternativa) {
  r <- posiciones(s)
  d <- abs(r - r_base)
  data.frame(
    decision        = decision,
    alternative     = alternativa,
    spearman_base   = cor(r, r_base, method = "spearman"),
    mean_abs_shift  = mean(d),
    max_abs_shift   = max(d),
    n_shift_over_10 = sum(d > 10),
    n_shift_over_20 = sum(d > 20),
    top10_kept      = length(intersect(top10(r), top10(r_base))),
    bottom10_kept   = length(intersect(bottom10(r), bottom10(r_base))),
    pearson_income  = cor(s, renta),
    spearman_income = cor(s, renta, method = "spearman"),
    same_quadrant   = sum(cuadrante(s) == q_base)
  )
}

oat <- list(comparar(s_base, "published", "HLI v1"))
anadir <- function(...) oat[[length(oat) + 1]] <<- comparar(...)

for (x in names(NORMAS)[-1]) {
  anadir(puntuar(matriz_z(x, names(PARQUE)[1], names(DEPORTE)[1], names(DENOM)[1]),
                 W_BASE, AGREGA[1]), "normalisation", x)
}
for (x in AGREGA[-1]) anadir(puntuar(Z_base, W_BASE, x), "aggregation", x)
for (x in names(PARQUE)[-1]) {
  anadir(puntuar(matriz_z(names(NORMAS)[1], x, names(DEPORTE)[1], names(DENOM)[1]),
                 W_BASE, AGREGA[1]), "park indicator", x)
}
anadir(puntuar(matriz_z(names(NORMAS)[1], names(PARQUE)[1], names(DEPORTE)[2],
                        names(DENOM)[1]), W_BASE, AGREGA[1]),
       "sports indicator", names(DEPORTE)[2])
anadir(puntuar(matriz_z(names(NORMAS)[1], names(PARQUE)[1], names(DEPORTE)[1],
                        names(DENOM)[2]), W_BASE, AGREGA[1]),
       "density denominator", names(DENOM)[2])
ETIQUETA <- c(comida = "healthy food", deporte = "sport",
              parques = "parks", fastfood = "fast food")
for (j in 1:4) {
  anadir(drop(Z_base[, -j] %*% rep(1 / 3, 3)), "drop one component",
         paste("without", ETIQUETA[[j]]))
}

# B2. Todas las decisiones a la vez (Monte Carlo) y reparto de la varianza -----

# Cada simulación sale de 9 números uniformes. Cada grupo es un factor.
GRUPOS <- list(weights = 1:4, normalisation = 5, aggregation = 6,
               "park indicator" = 7, "sports indicator" = 8,
               "density denominator" = 9)

decodificar <- function(u) {
  list(
    norma  = names(NORMAS)[min(floor(u[5] * 6) + 1, 6)],
    # un tercio aritmética, un tercio geométrica (dos suelos), un tercio Borda
    agr    = AGREGA[findInterval(u[6], c(0, 1/3, 1/2, 2/3))],
    parque = names(PARQUE)[min(floor(u[7] * 3) + 1, 3)],
    dep    = names(DEPORTE)[1 + (u[8] >= 0.5)],
    den    = names(DENOM)[1 + (u[9] >= 0.5)]
  )
}

# pesos = "band": cada peso entre -50 % y +50 % de 0,25 (luego suman 1)
# pesos = "simplex": cualquier reparto (Dirichlet uniforme), prueba de estrés
simular <- function(U, pesos = "band") {
  N <- nrow(U)
  R <- Q <- matrix(0L, N, n)
  res <- matrix(0, N, 3, dimnames = list(NULL, c("shift", "pearson", "spearman")))
  niveles <- vector("list", N)
  rk_renta <- rank(renta)
  for (k in seq_len(N)) {
    u <- U[k, ]
    v <- if (pesos == "band") W_BASE * (0.5 + u[1:4]) else -log(pmax(u[1:4], 1e-12))
    d <- decodificar(u)
    s <- puntuar(matriz_z(d$norma, d$parque, d$dep, d$den), v / sum(v), d$agr)
    r <- posiciones(s)
    R[k, ] <- r
    Q[k, ] <- cuadrante(s)
    res[k, ] <- c(mean(abs(r - r_base)), cor(s, renta), cor(rank(s), rk_renta))
    niveles[[k]] <- unlist(d)
  }
  list(R = R, Q = Q, res = res,
       niveles = as.data.frame(do.call(rbind, niveles)))
}

# Estimadores de Saltelli (primer orden) y Jansen (total). Con varias salidas
# (un ranking por barrio) se suman las varianzas parciales y las totales.
sobol <- function(fA, fB, fAB) {
  m  <- colMeans(rbind(fA, fB))
  cA <- sweep(fA, 2, m)
  cB <- sweep(fB, 2, m)
  V  <- sum(colMeans(rbind(cA, cB)^2))
  t(sapply(fAB, function(f) {
    cAB <- sweep(f, 2, m)
    c(S1 = sum(colMeans(cB * (cAB - cA))) / V,
      ST = sum(colMeans((cA - cAB)^2)) / (2 * V))
  }))
}

# Comprobación del estimador con un caso de solución conocida: y = x1 + 2*x2
# tiene índices 0,2 y 0,8.
set.seed(SEMILLA)
A0 <- matrix(runif(2 * 2e4), ncol = 2)
B0 <- matrix(runif(2 * 2e4), ncol = 2)
g  <- function(X) cbind(X[, 1] + 2 * X[, 2])
chk <- sobol(g(A0), g(B0), list(g(cbind(B0[, 1], A0[, 2])),
                                g(cbind(A0[, 1], B0[, 2]))))
stopifnot(max(abs(chk[, "S1"] - c(0.2, 0.8))) < 0.03,
          max(abs(chk[, "ST"] - c(0.2, 0.8))) < 0.03)

set.seed(SEMILLA + 1)
A <- matrix(runif(N_SOBOL * 9), N_SOBOL, 9)
B <- matrix(runif(N_SOBOL * 9), N_SOBOL, 9)
cat(sprintf("B. Sobol: %d evaluaciones del índice...\n",
            N_SOBOL * (length(GRUPOS) + 2)))
sim_A  <- simular(A)
sim_B  <- simular(B)
sim_AB <- lapply(GRUPOS, function(cols) {
  AB <- A
  AB[, cols] <- B[, cols]
  simular(AB)
})

tabla_sobol <- function(extraer, salida) {
  s <- sobol(extraer(sim_A), extraer(sim_B), lapply(sim_AB, extraer))
  data.frame(output = salida, factor = names(GRUPOS),
             first_order = s[, "S1"], total = s[, "ST"], row.names = NULL)
}
sob <- rbind(
  tabla_sobol(function(x) x$R, "rank of each neighbourhood"),
  tabla_sobol(function(x) x$res[, "pearson", drop = FALSE], "income correlation")
)
guardar(sob, "sens_sobol.csv")

# Muestra Monte Carlo = A y B (extracciones independientes)
mc_R   <- rbind(sim_A$R, sim_B$R)
mc_Q   <- rbind(sim_A$Q, sim_B$Q)
mc_res <- rbind(sim_A$res, sim_B$res)
mc_niv <- rbind(sim_A$niveles, sim_B$niveles)

set.seed(SEMILLA + 2)
sim_estres <- simular(matrix(runif(2 * N_SOBOL * 9), 2 * N_SOBOL, 9), "simplex")

# Solo decisiones técnicas (pesos, normalización, agregación): los indicadores
# quedan como en el HLI v1. Separa el efecto de cambiar qué se mide.
set.seed(SEMILLA + 5)
U_tec <- matrix(runif(2 * N_SOBOL * 9), 2 * N_SOBOL, 9)
U_tec[, 7:9] <- 0
sim_tec <- simular(U_tec)
stopifnot(all(sim_tec$niveles$parque == names(PARQUE)[1]),
          all(sim_tec$niveles$dep == names(DEPORTE)[1]),
          all(sim_tec$niveles$den == names(DENOM)[1]))

# Esquinas del espacio de diseño: todas las combinaciones de opciones con cada
# peso en su extremo (-50 % o +50 %). El muestreo al azar casi nunca llega ahí.
esquinas <- expand.grid(
  w_comida = c(0.5, 1.5), w_deporte = c(0.5, 1.5),
  w_parques = c(0.5, 1.5), w_fastfood = c(0.5, 1.5),
  normalisation = names(NORMAS), aggregation = AGREGA,
  park = names(PARQUE), sport = names(DEPORTE), denominator = names(DENOM),
  stringsAsFactors = FALSE
)
esquinas <- esquinas[!(esquinas$w_comida == 1.5 & esquinas$w_deporte == 1.5 &
                       esquinas$w_parques == 1.5 & esquinas$w_fastfood == 1.5), ]
piezas <- new.env()
esquinas$pearson <- vapply(seq_len(nrow(esquinas)), function(k) {
  e <- esquinas[k, ]
  clave <- paste(e$normalisation, e$park, e$sport, e$denominator)
  if (is.null(piezas[[clave]])) {
    piezas[[clave]] <- matriz_z(e$normalisation, e$park, e$sport, e$denominator)
  }
  w <- W_BASE * c(e$w_comida, e$w_deporte, e$w_parques, e$w_fastfood)
  cor(puntuar(piezas[[clave]], w / sum(w), e$aggregation), renta)
}, numeric(1))
peor <- esquinas[which.max(esquinas$pearson), ]
guardar(peor, "sens_esquina_maxima.csv")

# C. Ruido en los datos (decisiones del HLI v1) --------------------------------

distrito <- as.integer(factor(hli$CODDIS))

ruido <- function(tipo) {
  R   <- matrix(0L, N_RUIDO, n)
  cor_r <- numeric(N_RUIDO)
  for (k in seq_len(N_RUIDO)) {
    perturbar <- if (tipo == "count noise") {
      function(x) rpois(n, x)                      # bootstrap de POIs
    } else {
      rho <- runif(max(distrito), 0.7, 1)[distrito] # OSM incompleto por distrito
      function(x) rbinom(n, x, rho)
    }
    Z <- cbind(NORMAS[[1]](perturbar(n_com) / hli$area_km2),
               NORMAS[[1]](perturbar(n_dep) / hli$area_km2),
               NORMAS[[1]](par_01ha),
               1 - NORMAS[[1]](perturbar(n_rap) / hli$area_km2))
    s <- drop(Z %*% W_BASE)
    R[k, ] <- posiciones(s)
    cor_r[k] <- cor(s, renta)
  }
  list(R = R, cor = cor_r)
}
set.seed(SEMILLA + 3)
ruido_cnt <- ruido("count noise")
ruido_osm <- ruido("district gaps")

# Tabla por barrio -------------------------------------------------------------

cuantil <- function(M, p) apply(M, 2, quantile, probs = p, names = FALSE)

barrios_tab <- data.frame(
  neighbourhood    = hli$NOMBRE,
  district         = hli$NOMDIS,
  published_rank   = r_base,
  design_median    = cuantil(mc_R, 0.5),
  design_p05       = cuantil(mc_R, 0.05),
  design_p95       = cuantil(mc_R, 0.95),
  design_p_top10   = colMeans(mc_R <= 10),
  design_p_bottom10 = colMeans(mc_R >= n - 9),
  design_p_same_quadrant = colMeans(mc_Q == rep(q_base, each = nrow(mc_Q))),
  counts_p05       = cuantil(ruido_cnt$R, 0.05),
  counts_p95       = cuantil(ruido_cnt$R, 0.95),
  gaps_p05         = cuantil(ruido_osm$R, 0.05),
  gaps_p95         = cuantil(ruido_osm$R, 0.95)
) |> arrange(published_rank)
guardar(barrios_tab, "sens_barrios.csv")

# D. Titular HLI ↔ renta -------------------------------------------------------

set.seed(SEMILLA + 4)
boot_barrio <- replicate(N_BOOT, {
  i <- sample.int(n, replace = TRUE)
  cor(s_base[i], renta[i])
})
por_distrito <- split(seq_len(n), distrito)
boot_distrito <- replicate(N_BOOT, {
  i <- unlist(por_distrito[sample.int(length(por_distrito), replace = TRUE)],
              use.names = FALSE)
  cor(s_base[i], renta[i])
})

resumen_r <- function(x, decision, nivel) {
  data.frame(decision = decision, level = nivel, runs = length(x),
             p05 = quantile(x, 0.05, names = FALSE), median = median(x),
             p95 = quantile(x, 0.95, names = FALSE),
             share_negative = mean(x < 0),
             share_at_most_minus_0.2 = mean(x <= -0.2))
}
renta_tab <- list(resumen_r(mc_res[, "pearson"], "all choices", "all combinations"))
NOMBRE_NIVEL <- c(norma = "normalisation", agr = "aggregation",
                  parque = "park indicator", dep = "sports indicator",
                  den = "density denominator")
ORDEN <- list(norma = names(NORMAS), agr = AGREGA, parque = names(PARQUE),
              dep = names(DEPORTE), den = names(DENOM))
for (v in names(NOMBRE_NIVEL)) {
  for (nivel in ORDEN[[v]]) {
    renta_tab[[length(renta_tab) + 1]] <-
      resumen_r(mc_res[mc_niv[[v]] == nivel, "pearson"], NOMBRE_NIVEL[[v]], nivel)
  }
}
renta_tab <- do.call(rbind, renta_tab)
guardar(renta_tab, "sens_renta.csv")

# E. Validez -------------------------------------------------------------------

colnames(Z_base) <- ETIQUETA[colnames(Z_base)]
peso_efectivo <- function(Z, w, s) {
  apply(sweep(Z, 2, w, "*"), 2, function(z) cov(z, s) / var(s))
}
efectivo <- peso_efectivo(Z_base, W_BASE, s_base)
stopifnot(abs(sum(efectivo) - 1) < 1e-10)
guardar(data.frame(component = colnames(Z_base), nominal_weight = W_BASE,
                   share_of_index_variance = efectivo,
                   spearman_with_index = apply(Z_base, 2, cor, y = s_base,
                                               method = "spearman")),
        "sens_peso_efectivo.csv")

rho <- cor(Z_base, method = "spearman")
guardar(data.frame(component = rownames(rho), rho, check.names = FALSE),
        "sens_correlaciones.csv")

pca <- prcomp(Z_base, scale. = TRUE)
guardar(data.frame(component = colnames(Z_base), PC1 = pca$rotation[, 1],
                   PC2 = pca$rotation[, 2],
                   explained_PC1 = summary(pca)$importance[2, 1],
                   explained_PC2 = summary(pca)$importance[2, 2]),
        "sens_pca.csv")

# Cociente de comida: un solo indicador en lugar de dos que se compensan
# (misma forma que el mRFEI de los CDC, con las categorías de este proyecto).
tiendas  <- n_com + n_rap
cociente <- ifelse(tiendas > 0, n_com / tiendas, sum(n_com) / sum(tiendas))
Z3 <- cbind("food ratio" = NORMAS[[1]](cociente),
            sport = Z_base[, "sport"], parks = Z_base[, "parks"])
s3 <- drop(Z3 %*% rep(1 / 3, 3))
anadir(s3, "food block", "single food ratio (3 components)")
guardar(data.frame(component = colnames(Z3), nominal_weight = 1 / 3,
                   share_of_index_variance = peso_efectivo(Z3, rep(1 / 3, 3), s3)),
        "sens_peso_efectivo_cociente.csv")

oat_tab <- do.call(rbind, oat)
guardar(oat_tab, "sens_decisiones.csv")

# Por distrito: comprueba la lectura geográfica del índice publicado
distritos_tab <- data.frame(district = hli$NOMDIS, hli = s_base, rank = r_base,
                            top20 = r_base <= 20,
                            design = barrios_tab$design_median[match(hli$NOMBRE, barrios_tab$neighbourhood)]) |>
  group_by(district) |>
  summarise(neighbourhoods = n(), mean_hli = mean(hli),
            mean_published_rank = mean(rank), in_top20 = sum(top20),
            mean_design_median_rank = mean(design), .groups = "drop") |>
  arrange(mean_published_rank)
guardar(distritos_tab, "sens_distritos.csv")

# Resumen: las cifras sueltas que cita la nota ---------------------------------

SUR <- c("Carabanchel", "Usera", "Puente de Vallecas")
stopifnot(all(SUR %in% hli$NOMDIS))
sur_top10 <- apply(mc_R, 1, function(r) sum(hli$NOMDIS[r <= 10] %in% SUR))
ancho <- function(lo, hi) median(hi - lo)
# Nombres que cita el README
NOMBRADOS <- c("Comillas", "Abrantes", "Pradolongo", "Zofío", "San Isidro",
               "Valdemarín", "Recoletos", "Fuentelarreina", "El Viso",
               "Castellana", "Sol")
stopifnot(all(NOMBRADOS %in% hli$NOMBRE), !anyDuplicated(hli$NOMBRE))

cifras <- c(
  design_runs                    = nrow(mc_R),
  sobol_evaluations              = N_SOBOL * (length(GRUPOS) + 2),
  noise_runs                     = N_RUIDO,
  published_pearson_income       = cor(s_base, renta),
  published_spearman_income      = cor(s_base, renta, method = "spearman"),
  boot_neighbourhood_p025        = quantile(boot_barrio, 0.025, names = FALSE),
  boot_neighbourhood_p975        = quantile(boot_barrio, 0.975, names = FALSE),
  boot_district_p025             = quantile(boot_distrito, 0.025, names = FALSE),
  boot_district_p975             = quantile(boot_distrito, 0.975, names = FALSE),
  design_median_interval_width   = ancho(barrios_tab$design_p05, barrios_tab$design_p95),
  counts_median_interval_width   = ancho(barrios_tab$counts_p05, barrios_tab$counts_p95),
  gaps_median_interval_width     = ancho(barrios_tab$gaps_p05, barrios_tab$gaps_p95),
  design_mean_abs_shift          = mean(mc_res[, "shift"]),
  design_pearson_median          = median(mc_res[, "pearson"]),
  design_pearson_p05             = quantile(mc_res[, "pearson"], 0.05, names = FALSE),
  design_pearson_p95             = quantile(mc_res[, "pearson"], 0.95, names = FALSE),
  design_pearson_max             = max(mc_res[, "pearson"]),
  design_share_negative          = mean(mc_res[, "pearson"] < 0),
  corners_evaluated              = nrow(esquinas),
  corners_pearson_min            = min(esquinas$pearson),
  corners_pearson_max            = max(esquinas$pearson),
  corners_share_negative         = mean(esquinas$pearson < 0),
  technical_median_interval_width = median(cuantil(sim_tec$R, 0.95) - cuantil(sim_tec$R, 0.05)),
  technical_mean_abs_shift       = mean(sim_tec$res[, "shift"]),
  technical_pearson_p05          = quantile(sim_tec$res[, "pearson"], 0.05, names = FALSE),
  technical_pearson_p95          = quantile(sim_tec$res[, "pearson"], 0.95, names = FALSE),
  technical_share_negative       = mean(sim_tec$res[, "pearson"] < 0),
  named_min_share_same_quadrant  = min(barrios_tab$design_p_same_quadrant[barrios_tab$neighbourhood %in% NOMBRADOS]),
  design_share_spearman_negative = mean(mc_res[, "spearman"] < 0),
  stress_pearson_p05             = quantile(sim_estres$res[, "pearson"], 0.05, names = FALSE),
  stress_pearson_p95             = quantile(sim_estres$res[, "pearson"], 0.95, names = FALSE),
  stress_share_negative          = mean(sim_estres$res[, "pearson"] < 0),
  stress_median_interval_width   = median(cuantil(sim_estres$R, 0.95) - cuantil(sim_estres$R, 0.05)),
  counts_pearson_p05             = quantile(ruido_cnt$cor, 0.05, names = FALSE),
  counts_pearson_p95             = quantile(ruido_cnt$cor, 0.95, names = FALSE),
  gaps_pearson_p05               = quantile(ruido_osm$cor, 0.05, names = FALSE),
  gaps_pearson_p95               = quantile(ruido_osm$cor, 0.95, names = FALSE),
  n_top10_in_8_of_10_runs        = sum(barrios_tab$design_p_top10 >= 0.8),
  n_bottom10_in_8_of_10_runs     = sum(barrios_tab$design_p_bottom10 >= 0.8),
  n_same_quadrant_9_of_10_runs   = sum(barrios_tab$design_p_same_quadrant >= 0.9),
  south_in_top10_published       = sum(hli$NOMDIS[r_base <= 10] %in% SUR),
  south_in_top10_design_median   = median(sur_top10),
  south_in_top10_design_p05      = quantile(sur_top10, 0.05, names = FALSE),
  south_in_top10_design_p95      = quantile(sur_top10, 0.95, names = FALSE),
  neighbourhoods_no_healthy_food = sum(n_com == 0),
  median_healthy_food_pois       = median(n_com),
  median_sport_pois              = median(n_dep),
  median_fast_food_pois          = median(n_rap),
  neighbourhoods_under_5_food_outlets = sum(tiendas < 5),
  neighbourhoods_no_food_outlets = sum(tiendas == 0),
  spearman_area_healthy_food     = cor(hli$area_km2, n_com / hli$area_km2, method = "spearman"),
  spearman_area_sport            = cor(hli$area_km2, n_dep / hli$area_km2, method = "spearman"),
  spearman_area_fast_food        = cor(hli$area_km2, n_rap / hli$area_km2, method = "spearman"),
  min_area_km2                   = min(hli$area_km2),
  max_area_km2                   = max(hli$area_km2),
  park_polygons                  = nrow(parques),
  park_polygons_over_1ha         = sum(parques$area_m2 >= 1e4),
  outdoor_fitness_points         = sum(deporte$tipo == "fitness_station"),
  sport_pois                     = nrow(deporte),
  greengrocers                   = sum(comida$tipo == "greengrocer"),
  healthy_food_pois              = nrow(comida)
)
guardar(data.frame(metric = names(cifras), value = unname(cifras)),
        "sens_resumen.csv")

# Figuras ----------------------------------------------------------------------

AZUL <- "#257de0"; AZUL_SUAVE <- "#a9cbf3"; NARANJA <- "#f47230"
TINTA <- "#191919"; GRIS <- "#666666"
tema <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#ececec", linewidth = 0.3),
        text = element_text(colour = TINTA),
        axis.text = element_text(colour = GRIS),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(colour = GRIS),
        plot.title.position = "plot",
        legend.position = "top", legend.justification = "left")

fig <- barrios_tab |>
  mutate(group = ifelse(neighbourhood %in% NOMBRADOS,
                        "named in the project README", "other"))
p1 <- ggplot(fig, aes(published_rank, design_median, colour = group)) +
  geom_abline(slope = -1, intercept = 0, colour = "#b0b0b0", linetype = "dashed") +
  geom_linerange(aes(ymin = design_p05, ymax = design_p95,
                     linewidth = group, alpha = group)) +
  geom_point(size = 1.7) +
  geom_text_repel(data = filter(fig, neighbourhood %in% NOMBRADOS),
                  aes(label = neighbourhood), colour = TINTA, size = 3.3,
                  max.overlaps = Inf, box.padding = 0.6, seed = SEMILLA,
                  segment.colour = "#9a9a9a") +
  scale_colour_manual(values = c("named in the project README" = NARANJA,
                                 "other" = AZUL), name = NULL) +
  scale_linewidth_manual(values = c("named in the project README" = 1.1,
                                    "other" = 0.6), guide = "none") +
  scale_alpha_manual(values = c("named in the project README" = 0.75,
                                "other" = 0.35), guide = "none") +
  scale_y_reverse(breaks = c(1, 25, 50, 75, 100, 131)) +
  scale_x_continuous(breaks = c(1, 25, 50, 75, 100, 131)) +
  labs(title = "How far each neighbourhood's rank moves with the design choices",
       subtitle = sprintf(paste0("Median and 5-95%% range over %s combinations of weights, ",
                                 "normalisation,\naggregation and indicator definitions. ",
                                 "131 neighbourhoods of Madrid."),
                          format(nrow(mc_R), big.mark = ",")),
       x = "Published HLI rank (1 = best)",
       y = "Rank under alternative choices (1 = best)") +
  tema
ggsave(file.path(dir_fig, "15_sensibilidad_ranking.png"), p1, width = 10,
       height = 8, dpi = 150, bg = "white", device = grDevices::png, type = "cairo")

fig2 <- renta_tab |>
  mutate(row = factor(level, levels = rev(level)),
         decision = factor(decision, levels = unique(decision)))
p2 <- ggplot(fig2, aes(y = row)) +
  geom_vline(xintercept = 0, colour = TINTA, linewidth = 0.4) +
  geom_vline(xintercept = cor(s_base, renta), colour = NARANJA,
             linetype = "dashed", linewidth = 0.6) +
  geom_linerange(aes(xmin = p05, xmax = p95), colour = AZUL_SUAVE, linewidth = 2.4) +
  geom_point(aes(x = median), colour = AZUL, size = 2.6) +
  facet_grid(decision ~ ., scales = "free_y", space = "free_y", switch = "y",
             labeller = labeller(decision = label_wrap_gen(14))) +
  labs(title = "Does the negative HLI-income correlation survive?",
       subtitle = sprintf(paste0("Pearson r with net income per person. Median and 5-95%% range of the runs that use each option.\n",
                                 "Dashed line: published value (%.2f)."), cor(s_base, renta)),
       x = "Pearson r (HLI, income)", y = NULL) +
  tema +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 0, face = "bold"),
        panel.grid.major.y = element_blank())
ggsave(file.path(dir_fig, "16_sensibilidad_renta.png"), p2, width = 10,
       height = 7.5, dpi = 150, bg = "white", device = grDevices::png, type = "cairo")

# Reporte ----------------------------------------------------------------------

cat("\n=== Una decisión cada vez ===\n")
print(oat_tab |> mutate(across(where(is.numeric), \(x) round(x, 3))), row.names = FALSE)
cat("\n=== Índices de Sobol ===\n")
print(sob |> mutate(across(where(is.numeric), \(x) round(x, 3))), row.names = FALSE)
cat("\n=== HLI ↔ renta por decisión ===\n")
print(renta_tab |> mutate(across(where(is.numeric), \(x) round(x, 3))), row.names = FALSE)
cat("\n=== Resumen ===\n")
print(data.frame(metric = names(cifras), value = round(unname(cifras), 3)),
      row.names = FALSE)
cat("\n=== Barrios nombrados en el README ===\n")
print(barrios_tab |> filter(neighbourhood %in% NOMBRADOS), row.names = FALSE)
cat("\n✓ Sensibilidad completada: outputs/tables/sens_*.csv y figuras 15-16.\n")
