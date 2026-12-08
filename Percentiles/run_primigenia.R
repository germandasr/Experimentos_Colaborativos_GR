# run_primigenia.R  -  UNA corrida completa: baseline oficial (BF_nuevo) + el feature
# de Exp_42 (evolucion del percentil poblacional) + BO reusada de BASE + produccion 10 semillas,
# para UNA PRIMIGENIA. Se corre 6 veces (una por primigenia, cada una en su propia VM).
#
# A diferencia de COEFVAR/CLASICA (que corren su propia BO y luego la reusan entre si),
# esta variante reusa directamente la BO de Prim_BASE_<PRIM> (decision del equipo:
# el baseline ya probo que la BO no cambia entre variantes para una misma primigenia).
# Hay que copiar el BO_log.txt de Prim_BASE_<PRIM> a esta carpeta ANTES de lanzar.
#
# Se controla con variables de entorno (las pone el notebook Primigenia_XXXXX_PERCEVOL.ipynb):
#   PRIMIGENIA  semilla primigenia              (default 230047)
#   CONFIG      ruta del yaml                   (default config_nuevo.yaml)
#   DATA_DIR / EXP_DIR   carpetas de datasets y de experimentos (si no, las del yaml)
#   NOTIFY      1 = manda la notificacion ntfy del yaml (default 0: NO molestar al canal con muchas corridas)

# ======================================================================
# 1. Paquetes (BF_nuevo celda 2)
# ======================================================================
paquetes <- c("data.table", "R.utils", "rlist", "rlang", "ulimit", "primes", "bbotk", "mlr3", "mlr3mbo", "mlr3learners", "DiceKriging", "lightgbm", "yaml", "paradox")
faltan <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(faltan) > 0) install.packages(faltan)

# ======================================================================
# 2. Ambiente (BF_nuevo celda 3)
# ======================================================================
rm(list = ls(all.names = TRUE)) # remove all objects
gc(full = TRUE, verbose = FALSE) # garbage collection

library(data.table)
library(R.utils)
library(rlist)
library(rlang)
library(ulimit)
library(primes)
library(bbotk)
library(mlr3)
library(mlr3mbo)
library(mlr3learners)
# library(paradox)
library(DiceKriging)
library(lightgbm)

RNGkind("L'Ecuyer-CMRG") # generador de la plantilla, fijo para todo el script
options(scipen = 999)

# ======================================================================
# ### CAMBIO: parametros de esta corrida
# ======================================================================
PRIM      <- as.integer(Sys.getenv("PRIMIGENIA", "230047"))
CONFIG    <- Sys.getenv("CONFIG", "config_nuevo.yaml")
DATA_DIR  <- Sys.getenv("DATA_DIR", "")
EXP_DIR   <- Sys.getenv("EXP_DIR", "")
NOTIFY    <- Sys.getenv("NOTIFY", "0") == "1"
stopifnot(!is.na(PRIM))
cat("=== PERCEVOL | PRIMIGENIA:", PRIM, "===\n")

# ======================================================================
# notificar (celda 6)
# ======================================================================
notificar <- function( mensaje ) {
  if (!NOTIFY) return(invisible(NULL))   ### CAMBIO: sin notificacion salvo NOTIFY=1
  system( paste0( "curl -d ", '"', mensaje, '"', " ",  PARAM$notify ), intern=TRUE )
}

# ======================================================================
# memoria (celda 7)
# ======================================================================
action_abortar <- function( mensaje ){
  t0 <- format(Sys.time(), "%Y%m%d %H%M%S")
  cat( t0, "\n", file = "z-Rabort.txt", append = TRUE )
  arch <- "z-Rcanresume.txt"
  if( file.exists( arch ) )  file.remove( arch )
  stop( paste0("Abortando, " , mensaje ) )
}

action_limitar_memoria <- function( GB_min = 4 ) {
  MemTotal <- as.numeric(system("awk '/MemTotal/ {print $2}' /proc/meminfo", intern=TRUE))
  MemTotal <- as.integer( MemTotal/ 1024 - GB_min*1024 )
  if( MemTotal < 0 )  action_abortar( " No hay suficiente RAM para trabajar (min 4GB ) " )
  ulimit::memory_limit( MemTotal )
}

action_limitar_memoria( 4 )  # 4 GB para el OS

# ======================================================================
# tiempos (celda 8)
# ======================================================================
t_inicio_total <- Sys.time()
tiempos <- list()
marcar_tiempo <- function(etapa, t_desde) {
  dt <- as.numeric(difftime(Sys.time(), t_desde, units = "mins"))
  tiempos[[etapa]] <<- dt
  cat(sprintf("[tiempo] %s: %.1f min\n", etapa, dt))
  invisible(Sys.time())
}

# ======================================================================
# bitacora (celda 9)
# ======================================================================
bitacora <- function( st, arch= "bitacora.txt", verbose= TRUE ) {
  t0 <- Sys.time()
  MemLibre <- as.numeric(system("awk '/MemFree/ {print $2}' /proc/meminfo", intern=TRUE)) / (1024*1024)
  if (!file.exists(arch))  {
    linea <- "fecha\tmemLibre\tmensaje\n"
    cat(linea, file= arch)
  }
  linea <- paste0(format(t0, "%Y%m%d.%H%M%S"), "\t", round(MemLibre,1), "\t", st, "\n")
  cat(linea, file= arch, append= TRUE)
  if (verbose) cat(linea)
}

# ======================================================================
# ### CAMBIO (GERMAN): respaldo opcional a bucket (precaucion si se cae/autodestruye la VM)
# OJO: la BO en si no es resumible (si se cae a mitad de la BO, se reinicia desde cero);
# esto respalda el BO_log.txt ya terminado y cada semilla de produccion ya entrenada.
# ======================================================================
respaldar_bucket <- function(motivo = "") {
  if (is.null(PARAM$respaldo_bucket) || !nzchar(PARAM$respaldo_bucket)) return(invisible(NULL))
  destino <- paste0(PARAM$respaldo_bucket, "/", PARAM$experimento)
  system2("gcloud", c("storage", "rsync", shQuote(getwd()), shQuote(destino), "-r"))
  cat("[respaldo]", motivo, "->", destino, "\n")
}

# ======================================================================
# ### CAMBIO (GERMAN): FE Exp_42 - evolucion del percentil poblacional
# Para cada variable, en cada mes, calcula el percentil (0 a 1) del cliente
# respecto a todos sus pares de ese mes. Luego resta el percentil promedio
# de los meses ANTERIORES de ese mismo cliente (sin el actual): mide si viene
# ganando o perdiendo posicion relativa frente al resto de la cartera, inmune
# a la inflacion porque compara dentro del mismo mes, no en pesos nominales.
# Optimizado (lapply en un solo by=) igual que agregar_cv_historico de COEFVAR,
# para evitar el agrupamiento redundante por columna.
# ======================================================================
agregar_percentil_poblacional <- function(dataset, campos) {
  col_pct <- paste0(campos, "_pct_mes")
  dataset[, (col_pct) := lapply(campos, function(campo) {
    x <- get(campo)
    n_validos <- sum(!is.na(x))
    if (n_validos >= 1) {
      r <- frank(x, ties.method = "average", na.last = "keep")
      (r - 0.5) / n_validos
    } else {
      rep(NA_real_, length(x))
    }
  }), by = foto_mes]
  invisible(dataset)
}

agregar_evolucion_percentil <- function(dataset, campos) {
  setorder(dataset, numero_de_cliente, foto_mes)
  col_pct <- paste0(campos, "_pct_mes")
  col_out <- paste0(campos, "_pct_evol")
  dataset[, (col_out) := lapply(col_pct, function(cp) {
    p   <- get(cp)
    pn  <- replace(p, is.na(p), 0)
    cnt <- cumsum(!is.na(p))
    s1  <- cumsum(pn)
    cnt_prev <- shift(cnt, 1, fill = 0)
    s1_prev  <- shift(s1,  1, fill = 0)
    media_prev <- ifelse(cnt_prev >= 1, s1_prev / cnt_prev, NA_real_)
    p - media_prev
  }), by = numero_de_cliente]
  invisible(dataset)
}

# ======================================================================
# 2.1 yaml (celda 12)
# ======================================================================
config <- yaml::read_yaml(CONFIG, eval.expr = TRUE)   ### CAMBIO: ruta por variable de entorno

# ======================================================================
# parametros (celda 13)
# ======================================================================
PARAM <- list()
PARAM$data_dir <- normalizePath(
  if (nzchar(DATA_DIR)) DATA_DIR else config$directorios$datasets, mustWork = TRUE   ### CAMBIO
)
PARAM$exp_dir <- normalizePath(
  if (nzchar(EXP_DIR)) EXP_DIR else config$directorios$exp, mustWork = TRUE   ### CAMBIO
)

PARAM$semillas <- config$training$semillas
PARAM$semilla_primigenia <- PRIM   ### CAMBIO: la primigenia viene de afuera
PARAM$training_pct <- config$training$training_pct
PARAM$train <- config$training$train
PARAM$validate <- config$training$validate
PARAM$train_final <- config$training$train_final
PARAM$future <-  config$training$future
PARAM$cortes <- config$training$cortes
PARAM$trainingstrategy$undersampling <- config$training$undersampling

PARAM$hyperparametertuning$kmaldicion <- config$bayesian$kmaldicion
PARAM$hyperparametertuning$ksemillerio <- config$bayesian$ksemillerio
PARAM$hyperparametertuning$repe <- config$bayesian$repe
PARAM$hyperparametertuning$iteraciones <-config$bayesian$iteraciones
PARAM$hyperparametertuning$init <- config$bayesian$init

PARAM$notify <- config$notify
PARAM$respaldo_bucket <- config$respaldo_bucket   ### CAMBIO (GERMAN): "" = no hace respaldo

# ======================================================================
# directorios (celda 15)
# ======================================================================
if (!dir.exists(PARAM$data_dir)) stop("No existe el directorio de datasets: ", PARAM$data_dir)
if (!dir.exists(PARAM$exp_dir)) stop("No existe el directorio de experimentos: ", PARAM$exp_dir)

# ======================================================================
# ### CAMBIO: nombre del experimento
# ======================================================================
PARAM$experimento <- paste0("Prim_PERCEVOL_", PRIM)   ### CAMBIO (el yaml trae un solo nombre)

# ======================================================================
# celda 18
# ======================================================================
PARAM$semillas_finales_n <- config$training$semillas_finales

# ======================================================================
# celda 19
# ======================================================================
PARAM$lgbm$param_fijos <- config$lgbm$fijos

# ======================================================================
# celda 22
# ======================================================================
PARAM$hypeparametertuning$hs <- do.call(
  paradox::ps,
  config$lgbm$hs
)

# ======================================================================
# particionar (celda 23)
# ======================================================================
particionar <- function(data, division, agrupa = "", campo = "fold", start = 1, seed = NA) {
  if (!is.na(seed)) set.seed(seed, "L'Ecuyer-CMRG")
  bloque <- unlist(mapply(
    function(x, y) {rep(y, x)}, division, seq(from = start, length.out = length(division))))
  data[, (campo) := sample(rep(bloque, ceiling(.N / length(bloque))))[1:.N], by = agrupa]
}

# ======================================================================
# loguear (celda 24)
# ======================================================================
loguear <- function(preg, arch = NA, verbose = TRUE)
{
  t0 <- Sys.time()
  reg <- copy(preg)
  if ("feature_contri" %in% names(reg)) {
    reg$feature_contri <- reg$feature_contri[1]
  }
  archivo <- arch
  if (is.na(arch)) archivo <- paste0(folder, substitute(reg), ext)

  if (!file.exists(archivo))
  {
    linea <- paste0("fecha\t", paste(list.names(reg), collapse = "\t"), "\n")
    cat(linea, file = archivo)
  }

  linea <- paste0(format(t0, "%Y%m%d.%H%M%S"), "\t",
                  gsub(", ", "\t", toString(reg)), "\n")
  cat(linea, file = archivo, append = TRUE)
  if (verbose) cat(linea)
}

# ======================================================================
# 3. clase_ternaria / archivo del dataset (celda 26, tolerante a .csv.gz)
# ======================================================================
leer_header <- function(f) {
  cmd <- if (grepl("\\.gz$", f)) sprintf("gzip -dc '%s' | head -n 1", f) else sprintf("head -n 1 '%s'", f)
  names(fread(cmd = cmd, nrows = 0))
}
candidatos <- file.path(PARAM$data_dir, c("competencia_02_ternaria.csv.gz", "competencia_02.csv", "competencia_02.csv.gz"))
candidatos <- candidatos[file.exists(candidatos)]
con_ternaria <- Filter(function(f) "clase_ternaria" %in% leer_header(f), candidatos)

### CAMBIO (GERMAN): si no hay ninguno con clase_ternaria, la genero desde el crudo (BF_nuevo celda 27)
if (length(con_ternaria) == 0) {
  archivo_crudo <- file.path(PARAM$data_dir, "competencia_02_crudo.csv")
  if (!file.exists(archivo_crudo)) stop("No encuentro ni competencia_02 con clase_ternaria ni competencia_02_crudo.csv en ", PARAM$data_dir)
  archivo_ternaria_gen <- file.path(PARAM$data_dir, "competencia_02.csv")
  cat("Genero clase_ternaria desde", archivo_crudo, "...\n")

  dataset_gen <- fread(archivo_crudo)
  dsimple <- dataset_gen[, list(
    "pos" = .I,
    numero_de_cliente,
    periodo0 = as.integer(foto_mes / 100) * 12 + foto_mes %% 100)]
  setorder(dsimple, numero_de_cliente, periodo0)
  periodo_ultimo <- dsimple[, max(periodo0)]
  periodo_anteultimo <- periodo_ultimo - 1
  dsimple[, c("periodo1", "periodo2") :=
    shift(periodo0, n = 1:2, fill = NA, type = "lead"), numero_de_cliente]
  dsimple[periodo0 < periodo_anteultimo, clase_ternaria := "CONTINUA"]
  dsimple[periodo0 < periodo_ultimo &
    (is.na(periodo1) | periodo0 + 1 < periodo1),
    clase_ternaria := "BAJA+1"]
  dsimple[periodo0 < periodo_anteultimo & (periodo0 + 1 == periodo1)
    & (is.na(periodo2) | periodo0 + 2 < periodo2),
    clase_ternaria := "BAJA+2"]
  setorder(dsimple, pos)
  dataset_gen[, clase_ternaria := dsimple$clase_ternaria]
  fwrite(dataset_gen, file = archivo_ternaria_gen, sep = ",")
  rm(dataset_gen, dsimple); gc(verbose = FALSE)

  candidatos <- archivo_ternaria_gen
  con_ternaria <- Filter(function(f) "clase_ternaria" %in% leer_header(f), candidatos)
}

if (length(con_ternaria) == 0) stop("No encuentro un competencia_02 con clase_ternaria en ", PARAM$data_dir,
                                    " (corre antes la notebook BF_nuevo, que lo genera)")
archivo_ternaria <- con_ternaria[1]
cat("Uso:", archivo_ternaria, "\n")

# ======================================================================
# 4. Preprocesamiento (celda 29)
# ======================================================================
dir.create(file.path(PARAM$exp_dir, PARAM$experimento), showWarnings = FALSE, recursive = TRUE)
setwd(file.path(PARAM$exp_dir, PARAM$experimento))

dataset <- fread(archivo_ternaria, stringsAsFactors = TRUE)
dataset <- dataset[foto_mes <= max(PARAM$future)]
stopifnot("clase_ternaria" %in% colnames(dataset))
setorder(dataset, numero_de_cliente, foto_mes)
cat("Meses:", paste(sort(unique(dataset$foto_mes)), collapse = ", "), "|", nrow(dataset), "filas x", ncol(dataset), "columnas\n")
bitacora("Dataset lectura")

# ======================================================================
# ### CAMBIO: BO ya hecha? (resumabilidad simple ante reinicio de esta misma corrida)
# ======================================================================
n_bo <- PARAM$hyperparametertuning$init + PARAM$hyperparametertuning$iteraciones
BO_lista <- file.exists("BO_log.txt") && nrow(fread("BO_log.txt")) == n_bo
cat("BO_lista:", BO_lista, "\n")

# ======================================================================
# 4.1 Data quality (celda 31)
# ======================================================================
campos_excluidos <- config$training$campos_excluidos
campos_dq <- setdiff(colnames(dataset), campos_excluidos)
campos_dq <- campos_dq[sapply(dataset[, ..campos_dq], is.numeric)]

correcciones <- list()
for (mes in sort(unique(dataset$foto_mes))) {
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
cat("Variables pasadas a NA por mes:", nrow(correcciones), "\n")
if (nrow(correcciones) > 0) {
  print(correcciones)
  fwrite(correcciones, "data_quality_correcciones.csv")
}
bitacora("Data Quality")

# ======================================================================
# 4.2 FE historico (celda 34) + evolucion percentil poblacional (Exp_42, SIEMPRE para esta corrida)
# ======================================================================
bitacora("Feature Engineering Historico START")
campos_lag <- setdiff(colnames(dataset), campos_excluidos)
campos_lag <- campos_lag[sapply(dataset[, ..campos_lag], is.numeric)]
cat("Lags y deltas para", length(campos_lag), "variables\n")

t0 <- Sys.time()
dataset[, (paste0(campos_lag, "_lag1")) := shift(.SD, n = 1, fill = NA, type = "lag"), by = numero_de_cliente, .SDcols = campos_lag]
dataset[, (paste0(campos_lag, "_lag2")) := shift(.SD, n = 2, fill = NA, type = "lag"), by = numero_de_cliente, .SDcols = campos_lag]
for (campo in campos_lag) {
  dataset[, paste0(campo, "_delta1") := get(campo) - get(paste0(campo, "_lag1"))]
  dataset[, paste0(campo, "_delta2") := get(campo) - get(paste0(campo, "_lag2"))]
}
cat("Listo en", round(as.numeric(Sys.time() - t0, units = "secs"), 1), "seg |", ncol(dataset), "columnas\n")
bitacora("Feature Engineering Historico END")

### CAMBIO (GERMAN): Exp_42 - evolucion del percentil poblacional (parte del pipeline, no condicional)
t0_pe <- Sys.time()
agregar_percentil_poblacional(dataset, campos_lag)
agregar_evolucion_percentil(dataset, campos_lag)
dataset[, (paste0(campos_lag, "_pct_mes")) := NULL]  # columna intermedia, no se usa como feature
cat("Evolucion percentil agregada en", round(as.numeric(Sys.time() - t0_pe, units = "secs"), 1), "seg |", ncol(dataset), "columnas en total\n")
bitacora("Evolucion percentil END")

# ======================================================================
# 4.3 Meses (celda 36)
# ======================================================================
dataset[, clase01 := ifelse(clase_ternaria %in% c("BAJA+2", "BAJA+1"), 1L, 0L)]
dataset_train <- dataset[foto_mes %in% PARAM$train]
dfuture <- dataset[foto_mes %in% PARAM$future]
rm(dataset); gc(full = TRUE, verbose = FALSE)
dataset_train[, .N, list(foto_mes, clase_ternaria)]

# ======================================================================
# celda 37
# ======================================================================
particionar(dataset_train,
  division = c(PARAM$training_pct, 100L - PARAM$training_pct),
  agrupa = "clase_ternaria",
  seed = PARAM$semilla_primigenia # aqui se usa SU semilla
)

# ======================================================================
# celda 38
# ======================================================================
set.seed(PARAM$semilla_primigenia, kind = "L'Ecuyer-CMRG")
dataset_train[, azar := runif(nrow(dataset_train))]
dataset_train[, training := 0L]
dataset_train[
  foto_mes %in% PARAM$train & fold == 1 &
    (azar <= PARAM$trainingstrategy$undersampling | clase_ternaria %in% c("BAJA+1", "BAJA+2")),
  training := 1L
]

# ======================================================================
# celda 39
# ======================================================================
campos_buenos <- setdiff(
  colnames(dataset_train),
  c("clase_ternaria", "clase01", "fold", "azar", "training")
)
cat("Columnas para entrenar:", length(campos_buenos), "\n")

# ======================================================================
# celda 40 (solo si falta BO)
# ======================================================================
if (!BO_lista) {
validate_matrix <- data.matrix(dataset_train[fold == 2L, campos_buenos, with = FALSE])
}

# ======================================================================
# celda 41
# ======================================================================
bitacora("Training meses")

# ======================================================================
# 5.1 BO (celda 43)
# ======================================================================
giter <- 0
BO_log_previo <- NULL   ### CAMBIO (GERMAN): si se corto a mitad, retomo desde el ultimo iter guardado en vez de reiniciar
if (!BO_lista && file.exists("BO_log.txt")) {
  BO_log_previo <- fread("BO_log.txt")
  cat("BO_log.txt con", nrow(BO_log_previo), "evaluaciones previas -> retomo desde ahi\n")
}

# ======================================================================
# celda 44
# ======================================================================
primos <- generate_primes(min = 100000, max = 1000000)
set.seed(PARAM$semilla_primigenia, kind= "L'Ecuyer-CMRG")
sem_qty <- PARAM$hyperparametertuning$kmaldicion * PARAM$hyperparametertuning$ksemillerio
PARAM$semillas_BO <- sample(primos, sem_qty)
PARAM$semillas_BO
bitacora("Bayesian Optimization semillas")

# ======================================================================
# celda 45
# ======================================================================
Estimar_lightgbm_one <- function(xs, subiter, semillas_local) {
  param_completo <- modifyList(PARAM$lgbm$param_fijos, xs)
  xx <- copy(param_completo)

  tb_pred <- copy( dvalidate[, list( "clase01"= as.numeric(clase01) )])
  tb_pred[, prob:= 0.0 ]

  kpi <- list()
  kpi$arb_real <- c()
  kpi$hojas_total <- c()
  kpi$vhojas <- list()

  for( isem in seq_along(semillas_local)) {
    sem <- semillas_local[isem]
    param_completo$seed <- sem
    modelo <- lgb.train(
      data= dtrain,
      param= param_completo
    )

    lgb.save( modelo, file= "modelito.txt")
    kpi$res <- system( paste0( "grep leaf_value ", "modelito.txt",  " | wc" ), intern=TRUE )
    kpi$res1 <- strsplit( trimws(gsub("\\s+", " ", kpi$res)), " " )
    kpi$arb_real <- c( kpi$arb_real, as.integer( kpi$res1[[1]][1] ) )
    kpi$hojas_total <- c( kpi$hojas_total, as.integer( kpi$res1[[1]][2] ) )
    kpi$res2 <- system( "grep leaf_value modelito.txt | awk '{print NF}' " , intern=TRUE )
    kpi$vhojas[[isem]] <- unlist( as.integer( strsplit( trimws(gsub("\\s+", " ", kpi$res2)), " " ) ))

    prediccion <- predict(
      object= modelo,
      newdata= validate_matrix,
      num_iteration= param_completo$num_iterations
    )
    tb_pred[, prob:= prob + prediccion ]
  }

  setorder( tb_pred, -prob)
  tb_pred[, pos_acum := cumsum(clase01)]
  area <- tb_pred[ clase01==0, sum(pos_acum)]
  AUC <- (area / tb_pred[ clase01==0, .N ] ) / tb_pred[ clase01==0, max(pos_acum) ]

  xx$columnas <- ncol(dtrain)
  xx$registros <- nrow(dtrain)
  xx$validate <- nrow(validate_matrix)
  xx$ksemillerio <- length( semillas_local )
  xx$arbolitos <- mean(kpi$arb_real)
  xx$hojas_min <-  mean(unlist(lapply(kpi$vhojas,min)))
  xx$hojas_mean <- mean(unlist(lapply(kpi$vhojas,mean)))
  xx$hojas_max <- mean(unlist(lapply(kpi$vhojas,max)))
  xx$hojas_total <- sum(kpi$hojas_total)
  xx$subiter <- subiter
  xx$iter <- giter
  xx$metrica <- AUC
  return(xx)
}

# ======================================================================
# celda 46
# ======================================================================
Estimar_lightgbm <- function(xs) {
  flush.console()
  giter <<- giter + 1

  if (!is.null(BO_log_previo) && giter <= nrow(BO_log_previo)) {   ### CAMBIO (GERMAN): este candidato ya estaba evaluado, no reentreno
    cat(BO_log_previo$metrica[giter], "\t(cacheado)\n")
    bitacora(paste0("Bayesian Optimization  iter= ", giter, " (cacheado)"))
    set.seed(PARAM$semilla_primigenia, kind= "L'Ecuyer-CMRG")
    return(list(metrica = BO_log_previo$metrica[giter]))
  }

  semillas_local <- PARAM$semillas_BO[ seq(PARAM$hyperparametertuning$ksemillerio) ]
  res1 <- Estimar_lightgbm_one( xs, 1, semillas_local)

  cat( res1$metrica, "\t" )
  if( res1$metrica > GLOBAL_metrica_mayor &
      PARAM$hyperparametertuning$kmaldicion > 1 ) {
    menor <- res1$metrica
    for( i in 2:PARAM$hyperparametertuning$kmaldicion ) {
      desde <- PARAM$hyperparametertuning$ksemillerio * (i-1) + 1
      hasta <- desde + PARAM$hyperparametertuning$ksemillerio  - 1
      semillas_local <- PARAM$semillas_BO[ desde:hasta ]
      res <- Estimar_lightgbm_one( xs, i, semillas_local)
      cat( res$metrica, "\t" )
      if( res$metrica < menor ) {
          menor <- res$metrica
          res1 <- copy( res )
      }
    }
  }
  cat( "\n" )

  if( res1$metrica  > GLOBAL_metrica_mayor )  GLOBAL_metrica_mayor <<-  res1$metrica

  loguear(res1, "BO_log.txt")
  bitacora(paste0("Bayesian Optimization  iter= ", res1$iter ) )
  set.seed(PARAM$semilla_primigenia, kind= "L'Ecuyer-CMRG")  # le reordeno a mlr3MBO
  return( list( metrica = res1$metrica) )
}

# ======================================================================
# celdas 47-52: BO (se saltea si BO_lista)
# ======================================================================
if (!BO_lista) {
dtrain <- lgb.Dataset(
  data = data.matrix(dataset_train[training == 1L, campos_buenos, with = FALSE]),
  label = dataset_train[training == 1L, clase01],
  free_raw_data = FALSE
)
nrow(dtrain)
ncol(dtrain)
gc(full= TRUE, verbose= FALSE)
bitacora("dtrain creado")
dvalidate <- dataset_train[fold == 2L]
validate_matrix <- data.matrix(dataset_train[fold == 2L, campos_buenos, with = FALSE])
gc(full= TRUE, verbose= FALSE)
bitacora("validate_matrix creada")
t0_bo <- Sys.time()

kbayesiana <- "bayesiana.RDATA"
funcion_optimizar <- Estimar_lightgbm

objective <- ObjectiveRFun$new(
  fun = funcion_optimizar,
  domain = PARAM$hypeparametertuning$hs,
  codomain = ps(metrica = p_dbl(tags = "maximize")),
  id = "BO_lightgbm"
)

instance <- OptimInstanceBatchSingleCrit$new(
  objective = objective,
  terminator = trm("evals", n_evals = PARAM$hyperparametertuning$init + PARAM$hyperparametertuning$iteraciones)
)

surrogate <- srlrn(lrn("regr.km",
  optim.method = "BFGS",
  nugget.estim = TRUE,
  control = list(trace = FALSE)))

acq_function <- acqf("ei")

acq_optimizer <- acqo(
  optimizer = opt("random_search", batch_size = 1000),
  terminator = trm("evals", n_evals = 1000)
)

optimizer <- opt("mbo",
  loop_function = bayesopt_ego,
  surrogate = surrogate,
  acq_function = acq_function,
  acq_optimizer = acq_optimizer
)

bitacora("Bayesian Optimization configured")
bitacora("Bayesian Optimization START")
GLOBAL_metrica_mayor <- -Inf
bayesiana_salida <- optimizer$optimize(instance)
bitacora("Bayesian Optimization END")
cat("Evaluaciones de la BO:", nrow(instance$archive$data),
    "| esperadas:", PARAM$hyperparametertuning$init + PARAM$hyperparametertuning$iteraciones, "\n")

marcar_tiempo("bayesiana", t0_bo)
}
respaldar_bucket("bayesiana_fin")   ### CAMBIO (GERMAN)

# ======================================================================
# 6.1 hiperparametros (celda 55)
# ======================================================================
tb_bayesiana <- fread("BO_log.txt")
stopifnot(nrow(tb_bayesiana) == PARAM$hyperparametertuning$init + PARAM$hyperparametertuning$iteraciones)
setorder(tb_bayesiana, -metrica)
PARAM$out$lgbm$mejores_hiperparametros <- as.list(tb_bayesiana[1])

param_final <- modifyList(PARAM$lgbm$param_fijos,
  PARAM$out$lgbm$mejores_hiperparametros)

suppressWarnings(rm(dtrain, dvalidate, validate_matrix)); gc(full = TRUE, verbose = FALSE)

print(tb_bayesiana[1, list(num_iterations, num_leaves, min_sum_hessian_in_leaf, auc_validacion = metrica)])
bitacora("Final Training housekeeping")

# ======================================================================
# 6.2 semillas finales (celda 57)
# ======================================================================
primos <- generate_primes(min = 100000, max = 1000000)
set.seed(PARAM$semilla_primigenia, kind= "L'Ecuyer-CMRG")
PARAM$semillas_final <- sample(primos, PARAM$semillas_finales_n)
PARAM$semillas_final
bitacora("Final Training semillas")

# ======================================================================
# 6.3 Entrenamiento final (celda 59)
# ======================================================================
bitacora("Final Training START")
X_future <- data.matrix(dfuture[, campos_buenos, with = FALSE])
prob_semillas <- matrix(NA_real_, nrow = nrow(X_future), ncol = length(PARAM$semillas_final))

t0_prod <- Sys.time()
lista_importancia <- list()
tiempos_semillas <- list()

set.seed(PARAM$semilla_primigenia, kind= "L'Ecuyer-CMRG")
dataset_train[, azar := runif(.N)]
dataset_train_sample <- dataset_train[
  azar <= PARAM$trainingstrategy$undersampling | clase_ternaria %in% c("BAJA+1", "BAJA+2")
]

dtrain_final <- lgb.Dataset(
  data= data.matrix(dataset_train_sample[, campos_buenos, with = FALSE]),
  label= dataset_train_sample[, clase01]
)

for (j in seq_along(PARAM$semillas_final)) {
  sem <- PARAM$semillas_final[j]
  arch_j <- sprintf("prob_semilla_%02d.rds", j)          # si se cae la VM, se retoma desde la semilla que falta
  if (file.exists(arch_j)) { prob_semillas[, j] <- readRDS(arch_j); cat("Semilla", sem, "ya estaba\n"); next }
  t1 <- Sys.time()

  param_semilla <- param_final
  param_semilla$seed <- sem

  modelo_final <- lgb.train(
    data= dtrain_final,
    param= param_semilla
  )

  prob_semillas[, j] <- predict(modelo_final, X_future)
  saveRDS(prob_semillas[, j], arch_j)
  rm(modelo_final); gc(verbose = FALSE)
  dt_semilla <- round(as.numeric(Sys.time() - t1, units = "mins"), 2)
  tiempos_semillas[[j]] <- data.table(semilla = sem, minutos = dt_semilla)
  cat("Semilla", sem, "lista en", dt_semilla, "min\n")
  bitacora(paste0("Final Training  iter= ", j ) )
  respaldar_bucket(paste0("semilla_", j))   ### CAMBIO (GERMAN)
}

prob_final <- rowMeans(prob_semillas)
saveRDS(prob_semillas, "prob_202106_por_semilla.rds")

fwrite(rbindlist(tiempos_semillas), "tiempos_por_semilla.csv")
marcar_tiempo("produccion_semillerio", t0_prod)
bitacora("Final Training END")

# ======================================================================
# 7. Resultados (celda 61)
# ======================================================================
auc_rank <- function(y, p) {
  r <- frank(p, ties.method = "average")
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

gan_cliente <- ifelse(dfuture$clase_ternaria == "BAJA+2", 1072500, -27500)
gan_max_semilla <- sapply(seq_along(PARAM$semillas_final), function(j) max(cumsum(gan_cliente[order(-prob_semillas[, j])])))

tb_prediccion <- dfuture[, list(numero_de_cliente, foto_mes, clase_ternaria)]
tb_prediccion[, prob := prob_final]
tb_prediccion[, gan := ifelse(clase_ternaria == "BAJA+2", 1072500, -27500)]
auc_test <- auc_rank(dfuture$clase01, prob_final)

setorder(tb_prediccion, -prob)
tb_prediccion[, ganancia_acumulada := cumsum(gan)]
tb_prediccion[, gan_suave := frollmean(ganancia_acumulada, n=1001, align="center", na.rm=TRUE)]
tb_prediccion[, pos := sequence(.N)]

ganancia_max <- tb_prediccion[, max(gan_suave, na.rm=TRUE)]
envios_max <- tb_prediccion[which.max(gan_suave), pos]

cat("\n================ PERCEVOL", PRIM, ": train 28 meses, test 202106 ================\n")
cat("Columnas para entrenar:        ", length(campos_buenos), "\n")
cat("AUC en validacion (BO):        ", round(tb_bayesiana[1, metrica], 5), "\n")
cat("AUC en 202106 (ensamble):      ", round(auc_test, 5), "(target BAJA+1 y BAJA+2)\n")
cat("Mejores hiperparametros:        num_iterations =", tb_bayesiana[1, num_iterations],
    "| num_leaves =", tb_bayesiana[1, num_leaves],
    "| min_sum_hessian_in_leaf =", signif(tb_bayesiana[1, min_sum_hessian_in_leaf], 4), "\n")
cat("GANANCIA MAXIMA SUAVE (ensamble):    ", format(ganancia_max, big.mark = ".", scientific = FALSE), "\n")
cat("CANTIDAD DE ENVIOS (maximo):   ", envios_max, "\n")
cat("Ganancia maxima por semilla:    media", format(round(mean(gan_max_semilla)), big.mark = ".", scientific = FALSE),
    "| desvio", format(round(sd(gan_max_semilla)), big.mark = ".", scientific = FALSE), "\n")

notificar( ganancia_max )
bitacora("Final Training Resultados Reportar")

# ======================================================================
# celda 62
# ======================================================================
envios <- sort(unique(c(PARAM$cortes, envios_max)))
tabla_gan <- data.table(
  envios = envios,
  ganancia = sapply(envios, function(e) tb_prediccion[1:e, sum(gan)])
)
tabla_gan[, ganancia_M := ganancia / 1e6]
tabla_gan[, es_el_maximo := envios == envios_max]
print(tabla_gan)

fwrite(tabla_gan, "ganancia_por_envios.csv")
fwrite(tb_prediccion[, list(pos, prob, gan, ganancia_acumulada)], "curva_ganancia.csv")
fwrite(data.table(
  variante = "PERCEVOL", primigenia = PRIM, columnas = length(campos_buenos), auc_validacion_BO = tb_bayesiana[1, metrica], auc_202106 = auc_test,
  num_iterations = tb_bayesiana[1, num_iterations], num_leaves = tb_bayesiana[1, num_leaves],
  min_sum_hessian_in_leaf = tb_bayesiana[1, min_sum_hessian_in_leaf],
  ganancia_maxima = ganancia_max, envios_en_el_maximo = envios_max), "resumen.csv")
cat("\nArchivos guardados en", getwd(), "\n")

marcar_tiempo("TOTAL", t_inicio_total)
tiempos_tb <- data.table(etapa = names(tiempos), minutos = round(unlist(tiempos), 2))
fwrite(tiempos_tb, "tiempos_ejecucion.csv")
print(tiempos_tb)
bitacora("Final Training Resultados Cortes")

# ======================================================================
# celda 64 (tabla de cortes fijos)
# ======================================================================
cortes_ref <- sort(unique(c(PARAM$cortes, 10600, 12000)))
gan_acum_semilla <- sapply(seq_along(PARAM$semillas_final), function(j) {
  cumsum(gan_cliente[order(-prob_semillas[, j])])
})

tabla_ref <- data.table(
  envios            = cortes_ref,
  ensamble_M        = tb_prediccion$ganancia_acumulada[cortes_ref] / 1e6,
  semilla_media_M   = sapply(cortes_ref, function(e) mean(gan_acum_semilla[e, ])) / 1e6,
  semilla_sd_M      = sapply(cortes_ref, function(e) sd(gan_acum_semilla[e, ])) / 1e6,
  semilla_min_M     = sapply(cortes_ref, function(e) min(gan_acum_semilla[e, ])) / 1e6,
  semilla_max_M     = sapply(cortes_ref, function(e) max(gan_acum_semilla[e, ])) / 1e6
)

sd_ref <- mean(tabla_ref$semilla_sd_M)
max_ens <- max(tb_prediccion$ganancia_acumulada) / 1e6
cat("Maximo del ensamble:", round(max_ens, 2), "M | desvio medio por semilla:", round(sd_ref, 2), "M\n")
cat("Cortes a menos de 1 desvio del maximo:",
    paste(tabla_ref[ensamble_M >= max_ens - sd_ref, envios], collapse = ", "), "\n\n")

print(tabla_ref[, lapply(.SD, round, 2), .SDcols = names(tabla_ref)])
fwrite(tabla_ref, "tabla_referencia_cortes_fijos.csv")

# ======================================================================
# ### CAMBIO: marca de fin
# ======================================================================
fwrite(data.table(semilla = PARAM$semillas_final, ganancia_max_sin_suavizar = gan_max_semilla), "ganancia_max_por_semilla.csv")
file.create("DONE.txt")
bitacora("DONE")
respaldar_bucket("final")   ### CAMBIO (GERMAN)
