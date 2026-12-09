# =====================================================================
#  validacion_bloqueada.R — validación por departamento y robustez por periodos
#
#  Uso (consola de R en Positron, con el proyecto abierto como carpeta):
#      source("R/validacion_bloqueada.R")
#
#  A. Validación cruzada aleatoria frente a validación bloqueada por
#     departamento (se deja fuera un departamento, se estima con los otros 24
#     y se predice el que quedó fuera). Con datos de encuestas del INEI, la
#     validación aleatoria puede sobreestimar el desempeño porque los datos de
#     un mismo territorio se parecen entre sí (autocorrelación espacial).
#  B. Robustez del modelo de Heckman por periodo: 2014–2019 (antes de la
#     pandemia), 2020–2021 (pandemia) y 2022–2025 (después).
#
#  Guarda en outputs/tablas:
#     validacion_bloqueada_global.csv
#     validacion_bloqueada_departamentos.csv
#     robustez_periodos.csv
#  Tarda entre 20 y 60 minutos (60 Random Forest). Si se interrumpe, al volver
#  a ejecutarlo continúa desde donde quedó (guarda cada parte en datos/interim).
# =====================================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "02_funciones_limpieza.R"))
source(here::here("R", "03_funciones_modelado.R"))
source(here::here("R", "04_funciones_econometria.R"))
source(here::here("R", "05_funciones_segmentacion.R"))

inicio      <- Sys.time()
n_rf_bloque <- 60000       # filas de entrenamiento del Random Forest en cada partición
dir_cache   <- file.path(rutas$interim, "validacion_bloqueada")
dir.create(dir_cache, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------------
# A. Validación aleatoria frente a validación bloqueada por departamento
# ---------------------------------------------------------------------
cat("\n== A. Validación aleatoria frente a bloqueada por departamento\n")

base <- leer_base_modelo() %>% agregar_contexto(leer_base_contexto())
set.seed(semilla)
base <- base %>% mutate(fold_aleatorio = sample(rep(1:5, length.out = n())))
cat("  ", fmt(nrow(base)), "asalariados en", n_distinct(base$departamento), "departamentos\n")

# Igual que la receta del modelado, más step_novel(): si un departamento que
# quedó fuera tiene una categoría que no aparece en los otros 24, se trata
# como categoría nueva en vez de producir un error.
receta_bloque <- function(objetivo, datos) {
  recipe(as.formula(paste(objetivo, "~ .")),
         data = select(datos, all_of(c(objetivo, predictoras)))) %>%
    step_mutate(anio = as.character(anio)) %>%
    step_string2factor(anio) %>%
    step_novel(all_nominal_predictors()) %>%
    step_dummy(all_nominal_predictors()) %>%
    step_zv(all_predictors()) %>%
    step_normalize(all_numeric_predictors())
}

ajustar_bloque <- function(objetivo, modelo, entrenamiento) {
  d <- select(entrenamiento, all_of(c(objetivo, predictoras)))
  if (modelo == "random_forest" && nrow(d) > n_rf_bloque) {
    set.seed(semilla)
    d <- slice_sample(d, n = n_rf_bloque)
  }
  workflow() %>% add_recipe(receta_bloque(objetivo, d)) %>%
    add_model(modelos[[modelo]]) %>% fit(d)
}

# Predicciones fuera de muestra: cada grupo se predice con un modelo estimado sin él
predecir_fuera <- function(columna, modelo, objetivo) {
  archivo <- file.path(dir_cache, sprintf("%s_%s_%s.rds", columna, modelo, objetivo))
  if (file.exists(archivo)) return(readRDS(archivo))
  grupos <- sort(unique(base[[columna]]))
  pred <- map_dfr(grupos, function(g) {
    entr  <- base[base[[columna]] != g, ]
    prueb <- base[base[[columna]] == g, ]
    ajuste <- ajustar_bloque(objetivo, modelo, entr)
    tibble(grupo = as.character(g), departamento = prueb$departamento,
           real = prueb[[objetivo]], pred = predict(ajuste, prueb)$.pred)
  })
  saveRDS(pred, archivo)
  pred
}

esquemas <- c(fold_aleatorio = "Aleatoria (5 particiones)",
              departamento   = "Bloqueada por departamento")
combinaciones <- expand_grid(columna = names(esquemas),
                             modelo  = c("lineal", "random_forest"),
                             objetivo = objetivos)

predicciones <- pmap_dfr(combinaciones, function(columna, modelo, objetivo) {
  t0 <- Sys.time()
  p <- predecir_fuera(columna, modelo, objetivo)
  cat(sprintf("  %-28s %-14s %-22s %5.1f min\n", esquemas[[columna]], modelo, objetivo,
              as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  mutate(p, esquema = esquemas[[columna]], modelo = modelo, objetivo = objetivo)
})

metricas_vec <- function(real, pred) {
  tibble(rsq = rsq_vec(real, pred), rmse = rmse_vec(real, pred), mae = mae_vec(real, pred))
}

# Desempeño global: todas las predicciones fuera de muestra juntas, y la
# variación entre particiones (media y rango del R² de cada partición)
global <- predicciones %>%
  group_by(esquema, modelo, objetivo) %>%
  summarise(metricas_vec(real, pred), n = n(), .groups = "drop") %>%
  left_join(
    predicciones %>%
      group_by(esquema, modelo, objetivo, grupo) %>%
      summarise(r2 = rsq_vec(real, pred), .groups = "drop") %>%
      group_by(esquema, modelo, objetivo) %>%
      summarise(rsq_particion_min = min(r2), rsq_particion_max = max(r2),
                particiones = n(), .groups = "drop"),
    by = c("esquema", "modelo", "objetivo"))
guardar_tabla(global, "validacion_bloqueada_global")

# Desempeño dentro de cada departamento, con los dos esquemas
por_departamento <- predicciones %>%
  group_by(esquema, modelo, objetivo, departamento) %>%
  summarise(metricas_vec(real, pred), n = n(), .groups = "drop") %>%
  mutate(nombre_dep = unname(nombres_departamento[departamento]))
guardar_tabla(por_departamento, "validacion_bloqueada_departamentos")

cat("\n  R² fuera de muestra (todas las predicciones juntas):\n")
print(global %>% select(esquema, modelo, objetivo, rsq, rmse) %>%
        mutate(across(c(rsq, rmse), ~ round(.x, 3))), n = Inf)

# ---------------------------------------------------------------------
# B. Robustez del modelo de Heckman por periodo
# ---------------------------------------------------------------------
cat("\n== B. Heckman por periodo\n")

periodo_de <- function(anio) {
  case_when(anio <= 2019 ~ "2014–2019", anio <= 2021 ~ "2020–2021", TRUE ~ "2022–2025")
}
seleccion <- leer_base_seleccion() %>% mutate(periodo = periodo_de(anio))
base_p    <- leer_base_modelo() %>% mutate(periodo = periodo_de(anio))

# En cada periodo se estima el modelo completo: probit propio del periodo
# (etapa 1) y regresión multivariada con su λ (etapa 2)
robustez <- heckman_por_segmento(base_p, "periodo", seleccion = seleccion)
guardar_tabla(robustez, "robustez_periodos")

print(robustez %>% a_efectos() %>%
        filter(termino %in% c("anios_educ", "mujer", "lambda")) %>%
        select(segmento, objetivo, termino, estimacion, n_asalariados) %>%
        mutate(estimacion = round(estimacion, 3)), n = Inf)

cat(sprintf("\nListo en %.0f minutos. Tablas guardadas en outputs/tablas:\n",
            as.numeric(difftime(Sys.time(), inicio, units = "mins"))))
cat("  validacion_bloqueada_global.csv\n  validacion_bloqueada_departamentos.csv\n  robustez_periodos.csv\n")
