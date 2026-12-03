# Constrói um lookup de densidade da madeira a partir do Global Wood Density
# Database v.2 (GWDD v.2; Fischer et al. 2026, Zenodo 10.5281/zenodo.16919509).
#
# Saída: capitulo-03/0-raw/gwdd_v2_lookup.rds, uma lista com:
#   $especie : tibble(binomial, genus, family, meanWD, sdWD, n)
#   $genero  : tibble(genus, meanWD, sdWD, n)
#   $familia : tibble(family, meanWD, sdWD, n)
#   $global  : list(meanWD, sdWD)
#
# meanWD por espécie é a estimativa hierárquica wsg_est do arquivo agregado
# (recomendada pelos autores). O desvio-padrão (sdWD), usado na propagação de
# incerteza, é estimado da dispersão dos registros brutos (sd de wsg), com
# fallback para o nível de gênero / família / global quando há < 2 registros.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
})

DIR_GWDD <- "C:/Users/mathe/Downloads/global wood data density v2"
ARQ_SP   <- file.path(DIR_GWDD, "gwddagg_v2.2_species.csv")
ARQ_RAW  <- file.path(DIR_GWDD, "gwdd_v2.2.csv")
SAIDA    <- "capitulo-03/0-raw/gwdd_v2_lookup.rds"

message("Lendo agregado de espécies...")
agg <- read_csv(ARQ_SP, show_col_types = FALSE, progress = FALSE)

message("Lendo base bruta (73 MB)...")
raw <- read_csv(ARQ_RAW, show_col_types = FALSE, progress = FALSE,
                col_select = c(species, genus, family, wsg))

limpa <- function(x) str_squish(as.character(x))

# SD empírico por espécie (binômio) a partir dos registros brutos
raw <- raw %>%
  mutate(binomial = limpa(species), genus = limpa(genus), family = limpa(family)) %>%
  filter(is.finite(wsg), wsg > 0)

sd_sp <- raw %>%
  group_by(binomial) %>%
  summarise(sd_raw = ifelse(n() >= 2, sd(wsg), NA_real_), n_raw = n(), .groups = "drop")

sd_gen <- raw %>%
  group_by(genus) %>%
  summarise(meanWD = mean(wsg), sdWD = ifelse(n() >= 2, sd(wsg), NA_real_),
            n = n(), .groups = "drop")

sd_fam <- raw %>%
  group_by(family) %>%
  summarise(meanWD = mean(wsg), sdWD = ifelse(n() >= 2, sd(wsg), NA_real_),
            n = n(), .groups = "drop")

global_mean <- mean(raw$wsg)
global_sd   <- sd(raw$wsg)

# Espécie: média hierárquica wsg_est (agregado) + SD empírico (bruto)
especie <- agg %>%
  transmute(binomial = limpa(species), genus = limpa(genus), family = limpa(family),
            meanWD = wsg_est) %>%
  filter(is.finite(meanWD), meanWD > 0) %>%
  left_join(sd_sp, by = "binomial") %>%
  # fallback do SD: gênero -> família -> global
  left_join(sd_gen %>% select(genus, sd_gen = sdWD), by = "genus") %>%
  left_join(sd_fam %>% select(family, sd_fam = sdWD), by = "family") %>%
  mutate(sdWD = coalesce(sd_raw, sd_gen, sd_fam, global_sd),
         n = coalesce(n_raw, 0L)) %>%
  select(binomial, genus, family, meanWD, sdWD, n) %>%
  distinct(binomial, .keep_all = TRUE)

# Gênero: média das wsg_est das espécies (hierárquico) + SD empírico bruto
genero <- especie %>%
  group_by(genus) %>%
  summarise(meanWD = mean(meanWD), n = n(), .groups = "drop") %>%
  left_join(sd_gen %>% select(genus, sdWD), by = "genus") %>%
  mutate(sdWD = coalesce(sdWD, global_sd)) %>%
  filter(!is.na(genus), genus != "")

familia <- especie %>%
  group_by(family) %>%
  summarise(meanWD = mean(meanWD), n = n(), .groups = "drop") %>%
  left_join(sd_fam %>% select(family, sdWD), by = "family") %>%
  mutate(sdWD = coalesce(sdWD, global_sd)) %>%
  filter(!is.na(family), family != "")

lookup <- list(
  especie = especie,
  genero  = genero,
  familia = familia,
  global  = list(meanWD = global_mean, sdWD = global_sd),
  meta    = list(fonte = "GWDD v.2 (Fischer et al. 2026), Zenodo 10.5281/zenodo.16919509",
                 n_especies = nrow(especie), n_generos = nrow(genero),
                 construido_em = as.character(Sys.Date()))
)

saveRDS(lookup, SAIDA)
cat("Lookup salvo em", SAIDA, "\n")
cat("Espécies:", nrow(especie), "| Gêneros:", nrow(genero),
    "| Famílias:", nrow(familia), "\n")
cat("Global meanWD =", round(global_mean, 3), "sdWD =", round(global_sd, 3), "\n")
