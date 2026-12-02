## -----------------------------------------------------------------------------
#| label: setup
#| include: false
library(dplyr)
library(tidyr)
library(ggplot2)
library(survey)
library(srvyr)
theme_set(theme_minimal(base_size = 16))
col_a <- "#0077b6"; col_b <- "#f77f00"
options(width = 90, survey.lonely.psu = "adjust")
tab <- function(x, digits = 2, ...) {
  knitr::kable(x, digits = digits, format.args = list(big.mark = ".", decimal.mark = ","), ...)
}


## -----------------------------------------------------------------------------
#| label: carga
marco       <- readRDS(here::here("data", "Semillero", "semillero_marco.rds"))
incidencias <- readRDS(here::here("data", "Semillero", "semillero_incidencias.rds"))
encuestas   <- readRDS(here::here("data", "Semillero", "semillero_encuestas.rds"))


## -----------------------------------------------------------------------------
#| label: codigos
ED  <- c("No conocen al informante", "No contesta", "Fax", "Contestador",
         "Comunica / Ocupado", "Averiado")
ENR <- c("Entrevista aplazada con e-mail", "Entrevista aplazada en curso",
         "Entrevista rechazada", "Entrevista aplazada sin iniciar",
         "Contacto anulado por cierre de cuota", "Entrevista anulada",
         "Entrevista anulada (cuotas)", "Entrevista rechazada por supervisión")
ER  <- "Entrevista correcta"
NEC <- c("Falleció", "No participó en el programa")

incidencias <- incidencias |>
  filter(!is.na(incidencia)) |>
  mutate(result = case_when(incidencia %in% ED  ~ "ED",  incidencia %in% ENR ~ "ENR",
                            incidencia %in% ER  ~ "ER",  incidencia %in% NEC ~ "NEC"),
         result = factor(result, levels = c("ED", "ENR", "ER", "NEC")),
         estrato = paste(modalidad, tratamiento, sep = "-"))


## -----------------------------------------------------------------------------
#| label: tab-incid
#| echo: false
aapor <- c("Averiado" = "U", "Comunica / Ocupado" = "U", "Contestador" = "U",
           "Fax" = "U", "No contesta" = "U", "No conocen al informante" = "U",
           "Entrevista rechazada" = "R", "Entrevista rechazada por supervisión" = "R",
           "Entrevista anulada" = "R", "Entrevista anulada (cuotas)" = "O",
           "Contacto anulado por cierre de cuota" = "O",
           "Entrevista aplazada con e-mail" = "NC", "Entrevista aplazada en curso" = "R",
           "Entrevista aplazada sin iniciar" = "NC",
           "Entrevista correcta" = "I", "Falleció" = "NE",
           "No participó en el programa" = "NE")
incidencias |>
  count(result, incidencia, modalidad) |>
  pivot_wider(names_from = modalidad, values_from = n, values_fill = 0) |>
  mutate(AAPOR = aapor[incidencia]) |>
  relocate(AAPOR, .after = incidencia) |>
  rename(Grupo = result, `Incidencia CNC` = incidencia) |>
  tab() |> kableExtra::kable_styling(font_size = 14)


## -----------------------------------------------------------------------------
#| label: tasas
t1 <- incidencias |>
  count(modalidad, tratamiento, result) |>
  pivot_wider(names_from = result, values_from = n) |>
  mutate(n_lib = ED + ENR + ER + NEC,
         TR   = 100 * ER / (ER + ENR),                 # tasa del proyecto
         e    = (ER + ENR) / (ER + ENR + NEC),         # elegibilidad entre conocidos
         RR4  = 100 * ER / (ER + ENR + e * ED))        # tipo AAPOR RR4


## -----------------------------------------------------------------------------
#| label: tasas-tab
#| echo: false
t1 |> tab(digits = c(0, 0, 0, 0, 0, 0, 0, 1, 3, 1))


## -----------------------------------------------------------------------------
#| label: d0
Nh <- marco |> count(modalidad, tratamiento, name = "Nh")
nh <- incidencias |> count(modalidad, tratamiento, name = "nh")   # registros liberados

Fact1 <- Nh |>
  left_join(nh, by = c("modalidad", "tratamiento")) |>
  mutate(d0k = Nh / nh)


## -----------------------------------------------------------------------------
#| label: d0-tab
#| echo: false
Fact1 |> tab(digits = 2)


## -----------------------------------------------------------------------------
#| label: d1
adj1 <- incidencias |>
  left_join(Fact1, by = c("modalidad", "tratamiento")) |>
  group_by(modalidad, tratamiento) |>
  mutate(Sd0 = sum(d0k)) |>
  filter(result != "ED") |>                       # se eliminan los ED
  mutate(a1  = Sd0 / sum(d0k),
         d1k = a1 * d0k) |>
  ungroup()

adj2 <- adj1 |> filter(result != "NEC")           # paso 2b: no elegibles


## -----------------------------------------------------------------------------
#| label: d1-tab
#| echo: false
adj1 |>
  group_by(modalidad, tratamiento) |>
  summarise(`N̂ elegibles` = sum(d1k[result != "NEC"]),
            KN = n(), a1 = first(a1), d1k = first(d1k),
            `N (marco)` = first(Sd0), .groups = "drop") |>
  relocate(`N̂ elegibles`, .after = last_col()) |>
  tab(digits = c(0, 0, 0, 3, 2, 0, 0))


## -----------------------------------------------------------------------------
#| label: prop-arr
aux_arr <- marco |>
  filter(modalidad == "Arriendo") |>
  select(id_hogar, genero, departamento, ocupacion, afro, raizal, indigena,
         discapacidad, madre_cabeza, mayor65) |>
  mutate(genero = ifelse(is.na(genero) | genero == "OTRO", "FEMENINO", genero))

para_arr <- adj2 |>
  filter(modalidad == "Arriendo") |>
  mutate(y = as.integer(result == "ER")) |>       # 1 = responde, 0 = ENR
  left_join(aux_arr, by = "id_hogar")

mod_arr <- glm(y ~ genero + departamento + ocupacion + afro + raizal + indigena +
                 discapacidad + madre_cabeza + mayor65,
               data = para_arr, family = quasibinomial(link = "logit"))

para_arr$propensity <- predict(mod_arr, newdata = para_arr, type = "response")


## -----------------------------------------------------------------------------
#| label: prop-aho
vars_enf <- c("afro", "raizal", "palenquero", "indigena", "rrom",
              "madre_cabeza", "discapacidad")
aux_aho <- marco |>
  filter(modalidad == "Ahorro") |>
  select(id_hogar, genero, departamento, all_of(vars_enf)) |>
  mutate(enfoquediferencial = as.integer(if_any(all_of(vars_enf), ~ .x == "Si")))

para_aho <- adj2 |>
  filter(modalidad == "Ahorro") |>
  mutate(y = as.integer(result == "ER")) |>
  left_join(aux_aho, by = "id_hogar")

mod_aho <- glm(y ~ genero + departamento + enfoquediferencial,
               data = para_aho, family = quasibinomial(link = "logit"))

para_aho$propensity <- predict(mod_aho, newdata = para_aho, type = "response")

facprop <- bind_rows(para_arr, para_aho) |>
  filter(result == "ER") |>
  mutate(d2k = d1k / propensity)                  # ajuste individual


## -----------------------------------------------------------------------------
#| label: g-prop
#| fig-width: 11
#| fig-height: 4.6
#| code-fold: true
bind_rows(para_arr, para_aho) |>
  filter(!is.na(propensity)) |>
  mutate(Grupo = ifelse(result == "ER", "Respondiente", "No respondiente")) |>
  ggplot(aes(x = tratamiento, y = propensity, fill = Grupo)) +
  geom_boxplot(outlier.size = 0.6) +
  facet_wrap(~ modalidad) +
  scale_fill_manual(values = c(col_b, col_a)) +
  labs(x = NULL, y = "Propensión estimada", fill = NULL) +
  theme(legend.position = "top")


## -----------------------------------------------------------------------------
#| label: final
sumd1k <- adj2 |>
  group_by(modalidad, tratamiento) |>
  summarise(sumd1k = sum(d1k), .groups = "drop")

factorFIN <- facprop |>
  left_join(sumd1k, by = c("modalidad", "tratamiento")) |>
  group_by(modalidad, tratamiento) |>
  mutate(FACTOR = d2k * sumd1k / sum(d2k)) |>
  ungroup()


## -----------------------------------------------------------------------------
#| label: final-tab
#| echo: false
factorFIN |>
  group_by(modalidad, tratamiento) |>
  summarise(n = n(), `Σ FACTOR` = sum(FACTOR), Mín = min(FACTOR),
            Mediana = median(FACTOR), Máx = max(FACTOR),
            UWE = 1 + (sd(FACTOR) / mean(FACTOR))^2, .groups = "drop") |>
  tab(digits = c(0, 0, 0, 1, 2, 2, 2, 3))


## -----------------------------------------------------------------------------
#| label: calibrate
pre <- factorFIN |> mutate(estrato = factor(estrato))
dis_d2 <- svydesign(ids = ~1, strata = ~estrato, weights = ~d2k, data = pre)

N_hat <- sumd1k |> mutate(estrato = paste(modalidad, tratamiento, sep = "-"))
totales <- setNames(N_hat$sumd1k, paste0("estrato", N_hat$estrato))

dis_cal <- calibrate(dis_d2, formula = ~ estrato - 1, population = totales,
                     calfun = "linear")
summary(weights(dis_cal) - pre$FACTOR)


## -----------------------------------------------------------------------------
#| label: perfil
#| code-fold: true
perfil <- function(df, w) {
  df |> summarise(`% mujeres`  = 100 * weighted.mean(genero == "FEMENINO", {{ w }}),
                  `% Bogotá`   = 100 * weighted.mean(departamento == "BOGOTA D. C.", {{ w }}),
                  `% independ.`= 100 * weighted.mean(ocupacion == "INDEPENDIENTE", {{ w }}),
                  `% empleado` = 100 * weighted.mean(ocupacion == "EMPLEADO", {{ w }}),
                  .by = tratamiento)
}
eleg <- para_arr |> filter(!is.na(propensity))
bind_rows(
  `Elegibles (ER+ENR), d1` = perfil(eleg, d1k),
  `Respondientes, d1`      = perfil(filter(eleg, result == "ER"), d1k),
  `Respondientes, final`   = perfil(filter(factorFIN, modalidad == "Arriendo"), FACTOR),
  .id = "Base") |>
  arrange(tratamiento) |> tab(digits = 1)


## -----------------------------------------------------------------------------
#| label: diseno
datos <- encuestas |>
  inner_join(factorFIN |> select(id_contacto, tratamiento, estrato, FACTOR),
             by = "id_contacto") |>
  left_join(Nh |> mutate(estrato = paste(modalidad, tratamiento, sep = "-")) |>
              select(estrato, Nh), by = "estrato") |>
  mutate(estrato   = factor(estrato),
         propia    = as.integer(P214B == 1),     # ¿tiene vivienda propia?
         ahorra    = as.integer(P507 == 1),      # ¿el hogar ahorra?
         P903      = na_if(P903, 99L),           # 99 = NS/NR → NA
         mas_satis = as.integer(P903 == 1))

dis <- datos |>
  as_survey_design(ids = 1, strata = estrato, weights = FACTOR, fpc = Nh)
dis


## -----------------------------------------------------------------------------
#| label: estim
est <- dis |>
  group_by(modalidad, tratamiento) |>
  summarise(N_hat   = survey_total(vartype = NULL),
            propia  = survey_mean(propia,  vartype = "cv", proportion = TRUE),
            ahorra  = survey_mean(ahorra,  vartype = "cv", proportion = TRUE),
            escalera = survey_mean(P902,   vartype = "ci"))


## -----------------------------------------------------------------------------
#| label: estim-tab
#| echo: false
est |>
  mutate(across(c(propia, ahorra), ~ 100 * .x),
         across(c(propia_cv, ahorra_cv), ~ 100 * .x)) |>
  rename(`N̂` = N_hat, `% propia` = propia, `cv %` = propia_cv,
         `% ahorra` = ahorra, `cv % ` = ahorra_cv, `Cantril` = escalera,
         `LI` = escalera_low, `LS` = escalera_upp) |>
  tab(digits = c(0, 0, 0, 1, 2, 1, 2, 2, 2, 2))


## -----------------------------------------------------------------------------
#| label: contraste
# diferencia tratados - control en % de vivienda propia, por modalidad
svyby(~propia, ~modalidad + tratamiento, design = dis, svymean) |>
  svycontrast(list(`Ahorro: T - C`   = c(Ahorro.Tratado = 1,   Ahorro.Control = -1),
                   `Arriendo: T - C` = c(Arriendo.Tratado = 1, Arriendo.Control = -1))) * 100


## -----------------------------------------------------------------------------
#| label: dominio
# ahorro mensual medio ($) entre los hogares que ahorran (dominio)
dis |>
  filter(ahorra == 1) |>
  group_by(modalidad, tratamiento) |>
  summarise(ahorro_mes = survey_mean(P509, vartype = "cv"),
            mediana    = survey_median(P509, vartype = NULL))


## -----------------------------------------------------------------------------
#| label: comparacion
#| code-fold: true
comp <- datos |>
  left_join(adj1 |> select(id_contacto, d0k, d1k), by = "id_contacto") |>
  group_by(modalidad, tratamiento) |>
  summarise(`Sin pesos`  = 100 * mean(propia),
            `d0 (básico)` = 100 * weighted.mean(propia, d0k),
            `d1 (elegib.)` = 100 * weighted.mean(propia, d1k),
            `Final`      = 100 * weighted.mean(propia, FACTOR), .groups = "drop")
bind_rows(comp,
  datos |> left_join(adj1 |> select(id_contacto, d0k, d1k), by = "id_contacto") |>
    group_by(modalidad) |>
    summarise(tratamiento = "Total", `Sin pesos` = 100 * mean(propia),
              `d0 (básico)` = 100 * weighted.mean(propia, d0k),
              `d1 (elegib.)` = 100 * weighted.mean(propia, d1k),
              `Final` = 100 * weighted.mean(propia, FACTOR))) |>
  arrange(modalidad) |> tab(digits = 1)


## -----------------------------------------------------------------------------
#| label: naniar
library(naniar)
datos |>
  mutate(P509 = ifelse(ahorra == 1, P509, 0)) |>       # salto → 0, no faltante
  select(modalidad, tratamiento, P214B, P507, P509, P902, P903) |>
  miss_var_summary() |> head(4)


## -----------------------------------------------------------------------------
#| label: g-naniar
#| fig-width: 6
#| fig-height: 4.5
datos |>
  select(estrato, P902, P903) |>
  gg_miss_fct(fct = estrato) +
  labs(x = NULL)


## -----------------------------------------------------------------------------
#| label: g-vim
#| fig-width: 6
#| fig-height: 4.5
library(VIM)
datos |>
  select(P902, P903) |>
  as.data.frame() |>
  marginplot(pch = 19, cex = 0.6)


## -----------------------------------------------------------------------------
#| label: mcar
datos |>
  transmute(P903, P902, arriendo = as.integer(modalidad == "Arriendo"),
            tratado = as.integer(tratamiento == "Tratado"), propia, ahorra) |>
  mcar_test()


## -----------------------------------------------------------------------------
#| label: mar-glm
# ¿la omisión de P903 depende de variables observadas?
svyglm(I(is.na(P903)) ~ modalidad + tratamiento + P902,
       design = dis, family = quasibinomial()) |>
  summary() |> coef() |> round(3)


## -----------------------------------------------------------------------------
#| label: mice
library(mice)
library(mitools)
para_imp <- datos |>
  select(id_contacto, estrato, FACTOR, Nh, modalidad, tratamiento,
         propia, ahorra, P902, P903) |>
  mutate(P903 = factor(P903, labels = c("Más", "Igual", "Menos")))

imp <- mice(para_imp, m = 5, method = "polr", seed = 20241201, printFlag = FALSE,
            predictorMatrix = quickpred(para_imp, include = c("modalidad", "tratamiento", "P902"),
                                        exclude = c("id_contacto", "FACTOR", "Nh", "estrato")))

dis_mi <- svydesign(ids = ~1, strata = ~estrato, weights = ~FACTOR, fpc = ~Nh,
                    data = imputationList(complete(imp, "all")))
dis_mi <- update(dis_mi, mas_satis = as.numeric(P903 == "Más"))
with(dis_mi, svyby(~mas_satis, ~modalidad, svymean)) |>
  MIcombine() |> summary()

