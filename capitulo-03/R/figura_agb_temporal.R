# Figura científica: evolução temporal da AGB (Mg ha⁻¹) por tratamento.
# Um painel por fazenda (BH e ER), com T1–T6 e Controle (T7).
#
# Momentos:
#   - 1ª avaliação (~3 meses): 0-raw/1a_avaliacao_BA|MA_set.2024.xlsx
#   - Inventário final (~24 meses): saida/<COD>/resultados.rds (Ferez)
#
# Biomassa da 1ª avaliação também por Ferez et al. (2015), com D30/DAS em mm
# convertidos para cm e altura de cm para m. Tratamento sempre do GeoPackage.

user_lib <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(user_lib) && dir.exists(user_lib)) .libPaths(c(user_lib, .libPaths()))

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readxl)
  library(sf)
  library(ggplot2)
  library(BIOMASS)
  library(scales)
})
sf::sf_use_s2(FALSE)

# ---- raiz ------------------------------------------------------------------

candidatos <- c(
  Sys.getenv("MAXIC_RAIZ", unset = getwd()),
  file.path(getwd(), "capitulo-03"),
  dirname(getwd())
)
raiz <- normalizePath(candidatos[dir.exists(file.path(candidatos, "0-raw"))][1], winslash = "/")
source(file.path(raiz, "R", "analise_fazendas.R"))

dir_figs <- file.path(raiz, "saida", "figs")
dir.create(dir_figs, recursive = TRUE, showWarnings = FALSE)

# ---- datas de referência ---------------------------------------------------
# Implantação: BH mai–jun/2024; ER jun/2024.
# 1ª avaliação: BH 9–10/set/2024; ER 30/set–01/out/2024.
# Inventário final: mediana da data_coleta por fazenda.

DATA_PLANTIO <- c(BH = as.Date("2024-06-01"), ER = as.Date("2024-06-15"))
DATA_1A <- c(BH = as.Date("2024-09-09"), ER = as.Date("2024-09-30"))
ARQ_1A <- c(
  BH = "1a_avaliacao_BA_set.2024.xlsx",
  ER = "1a_avaliacao_MA_set.2024.xlsx"
)
# Eixo X fixo para a figura: plantio, 1ª medição e inventário final.
MESES_EIXO <- c(plantio = 0, primeira = 3, final = 24)

# Paleta científica (Okabe–Ito + preto no controle), T1–T6 coloridos, T7 preto.
PAL_TEMP <- c(
  "T1" = "#0072B2", "T2" = "#E69F00", "T3" = "#009E73",
  "T4" = "#CC79A7", "T5" = "#D55E00", "T6" = "#56B4E9",
  "Controle (T7)" = "#000000"
)

meses_apos <- function(data, plantio) {
  as.numeric(difftime(data, plantio, units = "days")) / 30.4375
}

# ---- limpeza de nome científico da 1ª avaliação ----------------------------

limpar_especie_1a <- function(x) {
  y <- as.character(x)
  y <- str_replace(y, "\\s*\\(.*$", "")
  y <- str_replace(y, "\\s+(Trecul\\.?|L\\.?|Huth|Mart\\.?|Vell\\.?|DC\\.?|Aubl\\.?|Sw\\.?|Jacq\\.?)\\s*$", "")
  y <- str_squish(y)
  morta <- grepl("morta", y, ignore.case = TRUE)
  ni <- grepl("não identificado|nao identificado|^0$|^0 ", y, ignore.case = TRUE) |
    grepl("^ni$", ascii_lower(y))
  y[morta | ni | y %in% c("", "NA")] <- NA_character_
  # Fica só Gênero + epíteto quando possível
  partes <- str_split(y, "\\s+")
  vapply(seq_along(partes), function(i) {
    p <- partes[[i]]
    if (length(p) == 0 || all(is.na(p))) return(NA_character_)
    if (length(p) == 1) return(p[1])
    paste(p[1], p[2])
  }, character(1))
}

# ---- leitura e AGB da 1ª avaliação -----------------------------------------

ler_1a_agb <- function(cod) {
  arq <- file.path(raiz, "0-raw", ARQ_1A[[cod]])
  d <- read_excel(arq, sheet = 1, skip = 1)
  names(d) <- c(
    "nome_parcela", "n_muda", "id", "trat_planilha", "especie_raw", "tipo",
    "altura_cm", "das1_mm", "das2_mm", "d30_1", "d30_2"
  )
  trat_gpkg <- sf::st_read(
    file.path(raiz, "0-raw", sprintf("parcelas_%s.gpkg", cod)),
    layer = "parcelas", quiet = TRUE
  ) %>%
    sf::st_drop_geometry() %>%
    transmute(parcela = as.integer(parcela), tratamento = as.character(tratamento))

  ind <- d %>%
    mutate(
      parcela = as.integer(str_extract(nome_parcela, "\\d+")),
      altura_cm = numero_br(altura_cm),
      das1_mm = numero_br(das1_mm),
      das2_mm = numero_br(das2_mm),
      d30_1 = numero_br(d30_1),
      d30_2 = numero_br(d30_2),
      # D30 e DAS estão em mm na planilha da 1ª avaliação → cm.
      d30_a_cm = ifelse(is.finite(d30_1) & d30_1 > 0, d30_1 / 10, NA_real_),
      d30_b_cm = ifelse(is.finite(d30_2) & d30_2 > 0, d30_2 / 10, NA_real_),
      das_a_cm = ifelse(is.finite(das1_mm) & das1_mm > 0, das1_mm / 10, NA_real_),
      das_b_cm = ifelse(is.finite(das2_mm) & das2_mm > 0, das2_mm / 10, NA_real_),
      tem_d30 = is.finite(d30_a_cm) | is.finite(d30_b_cm),
      # Preferência: D30; se ausente (muda < 30 cm), usa DAS.
      diam1 = ifelse(tem_d30, d30_a_cm, das_a_cm),
      diam2 = ifelse(tem_d30, d30_b_cm, das_b_cm),
      morta = grepl("morta", especie_raw, ignore.case = TRUE) | tipo %in% c("M", "m"),
      especie = limpar_especie_1a(especie_raw),
      altura_m = ifelse(is.finite(altura_cm) & altura_cm > 0, altura_cm / 100, NA_real_),
      sa_m2 = {
        a <- ifelse(is.finite(diam1) & diam1 > 0 & diam1 <= D30_MAX_PLAUSIVEL_CM, pi * (diam1 / 200)^2, 0)
        b <- ifelse(is.finite(diam2) & diam2 > 0 & diam2 <= D30_MAX_PLAUSIVEL_CM, pi * (diam2 / 200)^2, 0)
        s <- a + b
        ifelse(s > 0, s, NA_real_)
      }
    ) %>%
    filter(!morta) %>%
    select(parcela, id, especie, altura_m, sa_m2) %>%
    filter(is.finite(altura_m), altura_m > 0, is.finite(sa_m2), sa_m2 > 0)

  wd <- densidade_madeira(ind, cod, raiz)
  ind <- ind %>%
    left_join(wd, by = "especie") %>%
    mutate(agb_kg = agb_ferez(sa_m2, altura_m, wd))

  por_parcela <- ind %>%
    group_by(parcela) %>%
    summarise(
      agb_kg = sum(agb_kg, na.rm = TRUE),
      n_com_agb = sum(is.finite(agb_kg)),
      .groups = "drop"
    ) %>%
    mutate(agb_mg_ha = agb_kg / 1000 / (AREA_PARCELA_M2 / 10000)) %>%
    right_join(trat_gpkg, by = "parcela") %>%
    mutate(
      agb_kg = ifelse(is.na(agb_kg), 0, agb_kg),
      agb_mg_ha = ifelse(is.na(agb_mg_ha), 0, agb_mg_ha),
      n_com_agb = ifelse(is.na(n_com_agb), 0L, n_com_agb),
      momento = "1ª avaliação",
      data_ref = DATA_1A[[cod]],
      meses = MESES_EIXO[["primeira"]]
    )
  por_parcela
}

# Plantio: AGB = 0 em todas as parcelas (origem do eixo temporal).
ler_plantio_agb <- function(cod) {
  trat_gpkg <- sf::st_read(
    file.path(raiz, "0-raw", sprintf("parcelas_%s.gpkg", cod)),
    layer = "parcelas", quiet = TRUE
  ) %>%
    sf::st_drop_geometry() %>%
    transmute(
      parcela = as.integer(parcela),
      tratamento = as.character(tratamento),
      agb_mg_ha = 0,
      momento = "Plantio",
      meses = MESES_EIXO[["plantio"]]
    )
  trat_gpkg
}

# ---- AGB do inventário final (já Ferez) ------------------------------------

ler_final_agb <- function(cod) {
  res <- readRDS(file.path(raiz, "saida", cod, "resultados.rds"))
  data_med <- if ("data_coleta" %in% names(res$resumo)) {
    stats::median(res$resumo$data_coleta[res$resumo$tem_inventario], na.rm = TRUE)
  } else {
    as.Date("2026-07-01")
  }
  res$tratamentos$parcelas %>%
    transmute(
      parcela,
      tratamento = as.character(tratamento),
      agb_kg = agb_plantio_kg,
      agb_mg_ha = agb_plantio_kg / 1000 / (AREA_PARCELA_M2 / 10000),
      momento = "Inventário final",
      data_ref = as.Date(data_med),
      meses = MESES_EIXO[["final"]]
    )
}

# ---- resumo média ± SE por tratamento --------------------------------------

rotulo_trat <- function(x) {
  ifelse(x == "T7", "Controle (T7)", x)
}

resumir_serie <- function(parcelas_long) {
  parcelas_long %>%
    mutate(grupo = factor(rotulo_trat(tratamento), levels = names(PAL_TEMP))) %>%
    group_by(grupo, momento, meses) %>%
    summarise(
      n = n(),
      media = mean(agb_mg_ha, na.rm = TRUE),
      sd = stats::sd(agb_mg_ha, na.rm = TRUE),
      se = ifelse(n > 1, sd / sqrt(n), 0),
      .groups = "drop"
    ) %>%
    mutate(
      ymin = pmax(0, media - se),
      ymax = media + se
    )
}

# ---- gráfico ---------------------------------------------------------------

tema_figura <- function() {
  theme_classic(base_size = 11, base_family = "sans") +
    theme(
      plot.title = element_text(face = "bold", size = 12, hjust = 0),
      plot.subtitle = element_text(size = 9, color = "grey30"),
      axis.title = element_text(size = 11),
      axis.text = element_text(size = 10, color = "black"),
      legend.title = element_text(face = "bold", size = 10),
      legend.text = element_text(size = 9),
      legend.position = "bottom",
      legend.key.width = unit(1.1, "cm"),
      legend.key.height = unit(0.35, "cm"),
      panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3),
      panel.grid.minor = element_blank(),
      plot.margin = margin(8, 10, 6, 8)
    )
}

grafico_agb_temporal <- function(serie, nome_fazenda, cod) {
  # Pequeno deslocamento horizontal só nos marcadores/SE, para não empilhar
  # as barras no mesmo mês; as linhas ligam as médias sem deslocamento.
  serie_pts <- serie %>%
    group_by(meses) %>%
    mutate(
      n_g = n(),
      rank = as.integer(grupo) - (n_g + 1) / 2,
      meses_dod = meses + rank * 0.18
    ) %>%
    ungroup()
  ggplot() +
    geom_line(
      data = serie,
      aes(x = meses, y = media, color = grupo, group = grupo),
      linewidth = 0.7, alpha = 0.95
    ) +
    geom_errorbar(
      data = serie_pts,
      aes(x = meses_dod, ymin = ymin, ymax = ymax, color = grupo),
      width = 0.35, linewidth = 0.35, alpha = 0.85
    ) +
    geom_point(
      data = serie_pts,
      aes(x = meses_dod, y = media, color = grupo),
      size = 2.4, shape = 16
    ) +
    scale_color_manual(values = PAL_TEMP, name = NULL) +
    scale_x_continuous(
      name = "Months after planting",
      breaks = c(0, 3, 24),
      labels = c("0", "3", "24"),
      limits = c(-0.8, 25.5)
    ) +
    scale_y_continuous(
      name = expression(Aboveground~biomass~(Mg~ha^{-1})),
      labels = label_number(accuracy = 0.1, decimal.mark = "."),
      expand = expansion(mult = c(0.02, 0.08))
    ) +
    labs(
      title = paste0(nome_fazenda, " — temporal evolution of aboveground biomass"),
      subtitle = "Mean ± 1 SE among independent plots; AGB by Ferez et al. (2015). Control = T7 (usual restoration)."
    ) +
    guides(color = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(linewidth = 1, size = 2.8))) +
    tema_figura()
}

salvar_figura <- function(p, cod) {
  base <- file.path(dir_figs, sprintf("agb_temporal_%s", cod))
  # Só imagens (sem PDF), conforme pedido.
  ggsave(
    paste0(base, ".tiff"), p,
    width = 7.2, height = 5.2, dpi = 600, compression = "lzw"
  )
  ggsave(paste0(base, ".png"), p, width = 7.2, height = 5.2, dpi = 300)
  invisible(base)
}

# ---- execução --------------------------------------------------------------

tabelas <- list()
for (cod in c("BH", "ER")) {
  cat("\n====", cod, "====\n")
  a0 <- ler_plantio_agb(cod)
  a1 <- ler_1a_agb(cod)
  af <- ler_final_agb(cod)
  # Inventário final: só parcelas com inventário (já vêm de tratamentos$parcelas).
  # Plantio e 1ª avaliação: todas as parcelas do gpkg; na 1ª, sem inventário → AGB 0.
  long <- bind_rows(
    a0 %>% select(parcela, tratamento, agb_mg_ha, momento, meses),
    a1 %>% select(parcela, tratamento, agb_mg_ha, momento, meses),
    af %>% select(parcela, tratamento, agb_mg_ha, momento, meses)
  )
  serie <- resumir_serie(long)
  tabelas[[cod]] <- serie
  readr::write_csv(serie, file.path(dir_figs, sprintf("agb_temporal_%s_resumo.csv", cod)), na = "")
  readr::write_csv(long, file.path(dir_figs, sprintf("agb_temporal_%s_parcelas.csv", cod)), na = "")
  p <- grafico_agb_temporal(serie, NOMES_FAZENDA[[cod]], cod)
  caminhos <- salvar_figura(p, cod)
  cat("salvo:", caminhos, ".tiff/.png\n")
  print(as.data.frame(serie %>% arrange(meses, grupo)))
}

cat("\nFiguras em:", dir_figs, "\n")
