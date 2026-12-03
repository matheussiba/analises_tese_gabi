# Figura: sobrevivência por espécie (indivíduos vivos aos ~3 meses e aos ~24 meses).
# Um painel por fazenda. Salva TIFF + PNG em saida/figs/.

user_lib <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(user_lib) && dir.exists(user_lib)) .libPaths(c(user_lib, .libPaths()))

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readxl)
  library(ggplot2)
  library(patchwork)
  library(scales)
})

candidatos <- c(
  Sys.getenv("MAXIC_RAIZ", unset = getwd()),
  file.path(getwd(), "capitulo-03"),
  dirname(getwd())
)
raiz <- normalizePath(candidatos[dir.exists(file.path(candidatos, "0-raw"))][1], winslash = "/")
source(file.path(raiz, "R", "analise_fazendas.R"))

dir_figs <- file.path(raiz, "saida", "figs")
dir.create(dir_figs, recursive = TRUE, showWarnings = FALSE)

ARQ_1A <- c(
  BH = "1a_avaliacao_BA_set.2024.xlsx",
  ER = "1a_avaliacao_MA_set.2024.xlsx"
)
SHEET_1A <- c(
  BH = "Dados Campo Bahia",
  ER = "Dados Campo Maranhão"
)
SHEET_TIPO <- "Especies"
N_TOP_POR_TIPO <- 4L

# ---- limpeza de nomes -------------------------------------------------------

limpa_esp <- function(x) {
  x <- str_squish(as.character(x))
  x <- str_replace(x, "\\s*\\(.*\\)\\s*$", "")
  x <- str_replace(x, "\\s+(Lam\\.|Vell\\.|Sabine|Trecul\\.?|Perkins|Mart\\.|Aubl\\.)\\.?$", "")
  # normaliza case do binômio: Gênero + epíteto
  partes <- str_split(x, "\\s+")
  vapply(partes, function(p) {
    if (length(p) == 0 || all(is.na(p))) return(NA_character_)
    p[1] <- str_to_title(tolower(p[1]))
    if (length(p) > 1) p[-1] <- tolower(p[-1])
    paste(p, collapse = " ")
  }, character(1))
}

# ---- tipo funcional (lista de espécies da 1ª avaliação) ---------------------

ler_tipos <- function(cod) {
  arq <- file.path(raiz, "0-raw", ARQ_1A[[cod]])
  d <- read_excel(arq, SHEET_TIPO, col_names = FALSE, skip = 2)
  # colunas: cientifico, popular, nome final, tipo
  tibble(
    especie = limpa_esp(d[[1]]),
    tipo = str_squish(as.character(d[[4]]))
  ) %>%
    filter(!is.na(especie), especie != "", !is.na(tipo), tipo != "",
           !tipo %in% c("NI", "M", "NF", "Tipo")) %>%
    mutate(
      tipo = case_when(
        str_detect(tipo, regex("Rec\\.?\\s*APC|Recobrimento\\s*APC", ignore_case = TRUE)) ~ "Recobrimento APC",
        str_detect(tipo, regex("Div\\.?\\s*APC|Diversidade\\s*APC", ignore_case = TRUE)) ~ "Diversidade APC",
        str_detect(tipo, regex("^Rec\\b|Recobrimento", ignore_case = TRUE)) ~ "Recobrimento",
        str_detect(tipo, regex("^Div\\b|Diversidade", ignore_case = TRUE)) ~ "Diversidade",
        TRUE ~ "Outro"
      )
    ) %>%
    distinct(especie, .keep_all = TRUE)
}

# ---- contagens 3 meses e 24 meses -------------------------------------------

contar_3m <- function(cod) {
  arq <- file.path(raiz, "0-raw", ARQ_1A[[cod]])
  d <- read_excel(arq, SHEET_1A[[cod]], skip = 1)
  names(d) <- str_squish(names(d))
  esp <- d[["Espécie"]]
  morta <- grepl("morta|^1\\s*\\(|^1$", esp, ignore.case = TRUE)
  ni <- grepl("^0\\b|N[ÃA]O IDENT|NI FOTO|^2\\s*\\(", esp, ignore.case = TRUE)
  tibble(especie = limpa_esp(esp[!morta & !ni])) %>%
    filter(!is.na(especie), especie != "") %>%
    count(especie, name = "n_3m")
}

contar_24m <- function(cod) {
  res <- readRDS(file.path(raiz, "saida", cod, "resultados.rds"))
  res$individuos %>%
    filter(origem == "plantio") %>%
    mutate(especie = limpa_esp(especie)) %>%
    filter(!is.na(especie), especie != "", !str_detect(especie, regex("^ni$|não ident|nao ident", ignore_case = TRUE))) %>%
    count(especie, name = "n_24m")
}

montar <- function(cod) {
  # Tipos das duas fazendas (listas levemente diferentes; união cobre APC).
  tipos <- bind_rows(ler_tipos("BH"), ler_tipos("ER")) %>%
    distinct(especie, .keep_all = TRUE)
  full_join(contar_3m(cod), contar_24m(cod), by = "especie") %>%
    mutate(
      n_3m = coalesce(n_3m, 0L),
      n_24m = coalesce(n_24m, 0L),
      # Taxa só com casamento confiável: base >=10, sem inflar (>5%) e sem
      # desaparecimento total (n24=0 costuma ser reidentificação de gênero).
      sobrev = ifelse(
        n_3m >= 10 & n_24m >= 5 & n_24m <= 1.05 * n_3m,
        pmin(n_24m / n_3m, 1),
        NA_real_
      )
    ) %>%
    left_join(tipos, by = "especie") %>%
    mutate(tipo = coalesce(tipo, "Outro"))
}

PAL_TIPO <- c(
  "Recobrimento APC" = "#D55E00",
  "Diversidade APC"  = "#E69F00",
  "Recobrimento"     = "#0072B2",
  "Diversidade"      = "#56B4E9"
)
# A classe "Outro" é descartada da figura (só os quatro grupos do delineamento).
NIVEIS_TIPO <- names(PAL_TIPO)

grafico_sobrev <- function(tab, titulo) {
  # Top por tipo funcional (garante Diversidade APC / Recobrimento APC na figura),
  # entre espécies com taxa de sobrevivência confiável.
  top <- tab %>%
    filter(n_3m >= 10, !is.na(sobrev), tipo %in% NIVEIS_TIPO) %>%
    mutate(tipo = factor(tipo, levels = NIVEIS_TIPO)) %>%
    group_by(tipo) %>%
    arrange(desc(n_3m), .by_group = TRUE) %>%
    slice_head(n = N_TOP_POR_TIPO) %>%
    ungroup() %>%
    arrange(desc(n_3m)) %>%
    mutate(especie = factor(especie, levels = rev(unique(especie))))

  ggplot(top, aes(sobrev, especie, fill = tipo)) +
    geom_col(width = 0.72) +
    geom_text(
      aes(label = sprintf("%.0f→%.0f", n_3m, n_24m)),
      hjust = -0.1, size = 2.6, color = "#333333"
    ) +
    scale_fill_manual(values = PAL_TIPO, name = "Tipo", drop = FALSE) +
    scale_x_continuous(
      labels = label_percent(accuracy = 1),
      limits = c(0, 1.18),
      expand = c(0, 0)
    ) +
    labs(
      title = titulo,
      subtitle = "Sobrevivência = vivos aos ~24 meses ÷ vivos aos ~3 meses (rótulo: n₃ₘ → n₂₄ₘ). Até 4 espécies por tipo.",
      x = "Sobrevivência entre 3 e ~24 meses",
      y = NULL
    ) +
    theme_bw(base_size = 10) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      plot.title = element_text(face = "bold", size = 11),
      plot.subtitle = element_text(size = 8, color = "#444444"),
      axis.text.y = element_text(face = "italic", size = 8)
    )
}

salvar <- function(p, stem, width = 7.2, height = 5.6) {
  ggsave(file.path(dir_figs, paste0(stem, ".png")), p, width = width, height = height, dpi = 300, bg = "white")
}

bh_tab <- montar("BH")
er_tab <- montar("ER")
readr::write_csv(bh_tab, file.path(dir_figs, "sobrev_especie_BH.csv"), na = "")
readr::write_csv(er_tab, file.path(dir_figs, "sobrev_especie_ER.csv"), na = "")

p_bh <- grafico_sobrev(bh_tab, "Belo Horizonte")
p_er <- grafico_sobrev(er_tab, "Entre Rios")
p_comb <- (p_bh + labs(tag = "A")) / (p_er + labs(tag = "B")) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

salvar(p_bh, "sobrev_especie_BH")
salvar(p_er, "sobrev_especie_ER")
salvar(p_comb, "sobrev_especie_BH_ER", width = 7.4, height = 10.2)

# ---- Espécies prioritárias (biomassa/indivíduo x sobrevivência) -------------
# Nome popular a partir da planilha de espécies da 1ª avaliação.
ler_popular <- function() {
  ler_um <- function(cod) {
    d <- read_excel(file.path(raiz, "0-raw", ARQ_1A[[cod]]), SHEET_TIPO,
                    col_names = FALSE, skip = 2)
    tibble(especie = limpa_esp(d[[1]]), popular = str_squish(as.character(d[[2]])))
  }
  bind_rows(ler_um("BH"), ler_um("ER")) %>%
    filter(!is.na(especie), especie != "",
           !str_detect(especie, regex("^[012]$|não ident|nao ident|morta", ignore_case = TRUE))) %>%
    distinct(especie, .keep_all = TRUE)
}
POP <- ler_popular()

especies_prioritarias <- function(cod, nome, tab) {
  res <- readRDS(file.path(raiz, "saida", cod, "resultados.rds"))
  bio <- res$especies %>%
    mutate(especie = limpa_esp(especie)) %>%
    filter(n >= 5, is.finite(agb_kg), agb_kg > 0) %>%
    group_by(especie) %>%
    summarise(n = sum(n), agb_kg = sum(agb_kg), .groups = "drop") %>%
    mutate(agb_ind = agb_kg / n)
  top_bio <- bio %>% arrange(desc(agb_ind)) %>% slice_head(n = 10)
  top_sob <- tab %>% filter(!is.na(sobrev), n_3m >= 10, n_24m >= 5) %>%
    arrange(desc(sobrev)) %>% slice_head(n = 10)
  inter <- intersect(top_bio$especie, top_sob$especie)
  tibble(especie = inter) %>%
    left_join(top_bio %>% select(especie, agb_ind), by = "especie") %>%
    left_join(top_sob %>% select(especie, sobrev), by = "especie") %>%
    left_join(POP, by = "especie") %>%
    arrange(desc(agb_ind)) %>%
    transmute(
      Fazenda = nome,
      especie, popular = coalesce(popular, ""),
      agb_ind, sobrev_pct = 100 * sobrev
    )
}

prior <- bind_rows(
  especies_prioritarias("BH", "Belo Horizonte", bh_tab),
  especies_prioritarias("ER", "Entre Rios", er_tab)
)
readr::write_csv(prior, file.path(dir_figs, "especies_prioritarias.csv"), na = "")
cat("\nEspécies prioritárias:\n"); print(prior)
# remove TIFF antigos desta figura, se existirem
unlink(list.files(dir_figs, pattern = "^sobrev_especie_.*\\.tiff$", full.names = TRUE))

cat("Figuras em:", dir_figs, "\n")
cat("BH tipos no gráfico:\n")
print(
  bh_tab %>% filter(n_3m >= 10, !is.na(sobrev), tipo %in% NIVEIS_TIPO) %>%
    group_by(tipo) %>% arrange(desc(n_3m), .by_group = TRUE) %>% slice_head(n = N_TOP_POR_TIPO) %>%
    ungroup() %>% count(tipo)
)
cat("ER tipos no gráfico:\n")
print(
  er_tab %>% filter(n_3m >= 10, !is.na(sobrev), tipo %in% NIVEIS_TIPO) %>%
    group_by(tipo) %>% arrange(desc(n_3m), .by_group = TRUE) %>% slice_head(n = N_TOP_POR_TIPO) %>%
    ungroup() %>% count(tipo)
)
