# Exp_38 - walk-forward 4 folds: estadistica clasica: intervalo de prediccion t-Student (sin el mes actual)
# Protocolo: Experimentos_Colaborativos/Resultados_Otros_Experimentos/Walk_Forward (ventana 24 meses, gap 1 mes, test 1 mes).
# Sin BO: hiperparametros fijos por fold (tabla PARAM$folds). Parametros LightGBM fijos de config.yaml.
library(data.table)
library(yaml)
library(lightgbm)

RNGkind("L'Ecuyer-CMRG")
options(scipen = 999)

PRIM     <- as.integer(Sys.getenv("PRIMIGENIA", "230047"))
DATA_DIR <- Sys.getenv("DATA_DIR", "../datasets")
EXP_DIR  <- Sys.getenv("EXP_DIR", "../exp")
config   <- yaml::read_yaml("config.yaml", eval.expr = TRUE)

PARAM <- list()
PARAM$experimento      <- "Exp_38"
PARAM$undersampling    <- config$training$undersampling
PARAM$campos_excluidos <- config$training$campos_excluidos
PARAM$fijos            <- config$lgbm$fijos
PARAM$future           <- config$training$future
PARAM$semillas         <- c(736381, 445187, 755311, 339103, 892559, 925487)
PARAM$folds <- data.table(
  fold = 1:4,
  train_desde = c(201902, 201903, 201904, 201905),
  train_hasta = c(202101, 202102, 202103, 202104),
  test        = c(202103, 202104, 202105, 202106),
  num_iterations          = c(3660, 3880, 3361, 3894),
  num_leaves              = c(1962, 1789, 972, 2045),
  min_sum_hessian_in_leaf = c(0.0472, 0.0179, 0.0101, 0.0976)
)

exp_dir <- file.path(EXP_DIR, PARAM$experimento)
dir.create(exp_dir, showWarnings = FALSE, recursive = TRUE)
setwd(exp_dir)

dataset <- fread(file.path(DATA_DIR, "competencia_02.csv"), stringsAsFactors = TRUE)
dataset <- dataset[foto_mes <= max(PARAM$future)]
setorder(dataset, numero_de_cliente, foto_mes)
meses <- sort(unique(dataset$foto_mes))

# ======================================================================
# Data quality: meses con todos los valores en cero pasan a NA (igual que baseline)
# ======================================================================
campos_dq <- setdiff(colnames(dataset), PARAM$campos_excluidos)
campos_dq <- campos_dq[sapply(dataset[, ..campos_dq], is.numeric)]
correcciones <- list()
for (mes in meses) {
  filas <- which(dataset$foto_mes == mes)
  for (campo in campos_dq) {
    x <- dataset[[campo]][filas]
    if (!anyNA(x) && all(x == 0)) {
      set(dataset, i = filas, j = campo, value = NA)
      correcciones[[length(correcciones) + 1]] <- data.table(foto_mes = mes, variable = campo, filas = length(filas))
    }
  }
}
correcciones <- rbindlist(correcciones)
if (nrow(correcciones) > 0) fwrite(correcciones, "data_quality_correcciones.csv")

# ======================================================================
# Feature engineering: lags 1-2 y deltas 1-2 (base) + bloque del experimento
# ======================================================================
campos_orig <- setdiff(colnames(dataset), PARAM$campos_excluidos)
campos_orig <- campos_orig[sapply(dataset[, ..campos_orig], is.numeric)]
dataset[, (paste0(campos_orig, "_lag1")) := shift(.SD, n = 1, fill = NA, type = "lag"), by = numero_de_cliente, .SDcols = campos_orig]
dataset[, (paste0(campos_orig, "_lag2")) := shift(.SD, n = 2, fill = NA, type = "lag"), by = numero_de_cliente, .SDcols = campos_orig]
for (campo in campos_orig) {
  dataset[, paste0(campo, "_delta1") := get(campo) - get(paste0(campo, "_lag1"))]
  dataset[, paste0(campo, "_delta2") := get(campo) - get(paste0(campo, "_lag2"))]
}

campos_lag <- campos_orig

agregar_intervalo_prediccion <- function(dataset, campos, nivel_confianza = 0.95) {
  setorder(dataset, numero_de_cliente, foto_mes)
  alpha <- 1 - nivel_confianza

  for (campo in campos) {
    col_media   <- paste0(campo, "_media_hist")
    col_lim_inf <- paste0(campo, "_pred_inf")
    col_lim_sup <- paste0(campo, "_pred_sup")

    dataset[, c(col_media, col_lim_inf, col_lim_sup) := {
      x   <- get(campo)
      xn  <- replace(x, is.na(x), 0)
      x2n <- replace(x^2, is.na(x), 0)
      cnt <- cumsum(!is.na(x))
      s1  <- cumsum(xn)
      s2  <- cumsum(x2n)

      # "previo": todo hasta el mes anterior, sin el actual
      cnt_prev <- shift(cnt, 1, fill = 0)
      s1_prev  <- shift(s1,  1, fill = 0)
      s2_prev  <- shift(s2,  1, fill = 0)

      media  <- ifelse(cnt_prev >= 1, s1_prev / cnt_prev, NA_real_)
      var_   <- ifelse(cnt_prev >= 2, pmax((s2_prev - cnt_prev * media^2) / (cnt_prev - 1), 0), NA_real_)
      sd_    <- sqrt(var_)
      df     <- ifelse(cnt_prev >= 2, cnt_prev - 1, NA_real_)
      tcrit  <- qt(1 - alpha / 2, df)
      margen <- tcrit * sd_ * sqrt(1 + 1 / cnt_prev)

      list(media, media - margen, media + margen)
    }, by = numero_de_cliente]
  }
  invisible(dataset)
}

agregar_intervalo_prediccion(dataset, campos_lag, nivel_confianza = 0.95)  # Exp_38

# ======================================================================
# Walk-forward: 4 folds, 6 semillas por fold, sin BO
# ======================================================================
auc_rank <- function(y, p) {
  r <- frank(p, ties.method = "average")
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

campos_buenos <- setdiff(colnames(dataset), c("clase_ternaria", "clase01"))
dataset[, clase01 := as.integer(clase_ternaria %in% c("BAJA+2", "BAJA+1"))]
resumen_wf <- list()

for (k in seq_len(nrow(PARAM$folds))) {
  f <- PARAM$folds[k]
  dir.create(sprintf("Fold_%d", k), showWarnings = FALSE)
  tr_meses <- meses[meses >= f$train_desde & meses <= f$train_hasta]
  stopifnot(length(tr_meses) == 24)

  idx_tr <- dataset$foto_mes %in% tr_meses
  set.seed(PRIM, kind = "L'Ecuyer-CMRG")
  azar <- runif(sum(idx_tr))
  sel <- rep(FALSE, nrow(dataset))
  sel[idx_tr] <- azar <= PARAM$undersampling | dataset$clase01[idx_tr] == 1L

  dtrain <- lgb.Dataset(
    data  = data.matrix(dataset[sel, ..campos_buenos]),
    label = dataset$clase01[sel]
  )
  X_test <- data.matrix(dataset[foto_mes == f$test, ..campos_buenos])
  dtest  <- dataset[foto_mes == f$test]
  gan_cliente <- ifelse(dtest$clase_ternaria == "BAJA+2", 1072500, -27500)

  params_fold <- modifyList(PARAM$fijos, list(
    num_iterations = f$num_iterations,
    num_leaves = f$num_leaves,
    min_sum_hessian_in_leaf = f$min_sum_hessian_in_leaf
  ))

  prob <- matrix(NA_real_, nrow = nrow(X_test), ncol = length(PARAM$semillas))
  for (j in seq_along(PARAM$semillas)) {
    p <- params_fold
    p$seed <- PARAM$semillas[j]
    modelo <- lgb.train(data = dtrain, params = p)
    prob[, j] <- predict(modelo, X_test)
  }
  prob_final <- rowMeans(prob)
  auc_test <- auc_rank(dtest$clase01, prob_final)

  tb <- data.table(numero_de_cliente = dtest$numero_de_cliente, prob = prob_final, gan = gan_cliente)
  setorder(tb, -prob)
  tb[, ganancia_acumulada := cumsum(gan)]
  tb[, gan_suave := frollmean(ganancia_acumulada, n = 1001, align = "center", na.rm = TRUE)]
  tb[, pos := sequence(.N)]
  ganancia_max <- tb[, max(gan_suave, na.rm = TRUE)]
  envios_max <- tb[which.max(gan_suave), pos]

  fwrite(data.table(
    fold = k, mes_train_desde = f$train_desde, mes_train_hasta = f$train_hasta, mes_test = f$test,
    columnas = length(campos_buenos), auc_test = auc_test,
    num_iterations = f$num_iterations, num_leaves = f$num_leaves,
    min_sum_hessian_in_leaf = f$min_sum_hessian_in_leaf,
    ganancia_maxima = ganancia_max, envios_en_el_maximo = envios_max
  ), file.path(sprintf("Fold_%d", k), "resumen.csv"))
  fwrite(tb[, list(pos, numero_de_cliente, prob, gan, ganancia_acumulada)],
         file.path(sprintf("Fold_%d", k), "curva_ganancia.csv"))

  resumen_wf[[k]] <- data.table(fold = k, mes_test = f$test, ganancia_maxima = ganancia_max,
                                envios_en_el_maximo = envios_max, auc_test = auc_test)
  cat(sprintf("Fold %d | test %d | AUC %.5f | ganancia max %s | envios %d\n",
              k, f$test, auc_test, format(round(ganancia_max), big.mark = "."), envios_max))
  rm(dtrain, X_test, dtest, prob, modelo); gc(verbose = FALSE)
}

fwrite(rbindlist(resumen_wf), "resumen_walkforward.csv")
cat("DONE Exp_38\n")
