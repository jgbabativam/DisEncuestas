options(warn = -1)

rm(list = ls())

library(pacman)
p_load(tidyverse, haven, psych)

url <- "https://github.com/jgbabativam/DisEncuestas/raw/main/data/GHQ28.sav"

ghq <- read_sav(url)


glimpse(ghq)


modulos <- list(
  somatico   = paste0("a", 1:7),
  ansiedad   = paste0("b", 1:7),
  disfuncion = paste0("c", 1:7),
  depresion  = paste0("d", 1:7)
)

fiab <- sapply(modulos, \(v) {
  a <- psych::alpha(ghq[v], warnings = FALSE)
  c(items = length(v), alfa = a$total$raw_alpha, r_media = a$total$average_r)
})
round(t(fiab), 3)


af <- psych::alpha(ghq[modulos$depresion],
                   warnings = FALSE)

data.frame(
  r_item_total = af$item.stats$r.drop,
  alfa_sin_item = af$alpha.drop$raw_alpha,
  row.names = modulos$depresion) |>
  round(2)

depresion <- ghq |> select(starts_with("d"))
  
  
om <- omega(depresion, nfactors = 1, plot = FALSE)
c(alfa = om$alpha, omega_total = om$omega.tot) |> round(3)


###### FActorial Exploratorio

glimpse(ghq)

items_ghq <- ghq |> select(-sexo, -edad)   
R <- cor(items_ghq, use = "pair")
KMO(R)$MSA |> round(3)

cortest.bartlett(R, n = nrow(ghq))[1:3] |>
  unlist() |> signif(3)

set.seed(12345)

invisible(capture.output(
  pa <- fa.parallel(items_ghq, fa = "fa", n.iter = 50,
                    main = "", show.legend = FALSE)))


#nfactores <- pa$nfact
nfactores <- 4
?fa
afe <- fa(items_ghq, nfactors = nfactores, 
          rotate = "equamax", fm = "minres")


col_a <- "#0077b6"
cargas <- unclass(afe$loadings)
cargas_tab <- as.data.frame(cargas) |>
  mutate(item = rownames(cargas), h2 = afe$communality) |>
  pivot_longer(starts_with("MR"), names_to = "factor", values_to = "carga")



orden <- names(items_ghq)

cargas_tab |>
  mutate(item = factor(item, levels = orden),
         modulo = case_when(item %in% modulos$somatico ~ "Somático",
                            item %in% modulos$ansiedad ~ "Ansiedad",
                            item %in% modulos$disfuncion ~ "Disfunción",
                            item %in% modulos$depresion ~ "Depresión"),
         modulo = factor(modulo, levels = c("Somático", "Ansiedad",
                                            "Disfunción", "Depresión")),
         lab = ifelse(abs(carga) >= 0.5, sprintf("%.1f", carga), "")) |>
  ggplot(aes(item, factor, fill = carga)) + geom_tile(colour = "white") +
  geom_text(aes(label = lab), size = 3) +
  facet_grid(~modulo, scales = "free_x", space = "free_x") +
  scale_fill_gradient2(low = "#c1121f", mid = "white", high = col_a, limits = c(-1, 1)) +
  labs(x = NULL, y = NULL, fill = "Carga") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5))








