# Figura por fazenda: indivíduos vivos aos ~24 meses por espécie, em cada parcela.
# Facetas = parcelas; barras = espécies (todas as presentes na parcela), coloridas
# pelo tipo funcional. Métrica = contagem de vivos (plantio) aos ~24 meses.
# Salva um PNG por fazenda em saida/figs/. Sem TIFF.

user_lib <- Sys.getenv("R_LIBS_USER", unset = "")
if (nzchar(user_lib) && dir.exists(user_lib)) .libPaths(c(user_lib, .libPaths()))

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(readxl)
  library(ggplot2)
  library(scales)
})

candidatos <- c(
  Sys.getenv("MAXIC_RAIZ", unset = getwd()),
  file.path(getwd(), "capitulo-03"),
  dirname(getwd())
)
raiz <- normalizePath(candidatos[dir.exists(file.path(candidatos, "0-raw"))][1], winslash = "/")

dir_figs <- file.path(raiz, "saida", "figs")
dir.create(dir_figs, recursive = TRUE, showWarnings = FALSE)

ARQ_1A <- c(BH = "1a_avaliacao_BA_set.2024.xlsx", ER = "1a_avaliacao_MA_set.2024.xlsx")
SHEET_TIPO <- "Especies"

limpa_esp <- function(x) {
  x <- str_squish(as.character(x))
  x <- str_replace(x, "\\s*\\(.*\\)\\s*$", "")
  x <- str_replace(x, "\\s+(Lam\\.|Vell\\.|Sabine|Trecul\\.?|Perkins|Mart\\.|Aubl\\.)\\.?$", "")
  partes <- str_split(x, "\\s+")
  vapply(partes, function(p) {
    if (length(p) == 0 || all(is.na(p))) return(NA_character_)
    p[1] <- str_to_title(tolower(p[1]))
    if (length(p) > 1) p[-1] <- tolower(p[-1])
    paste(p, collapse = " ")
  }, character(1))
}

ler_tipos <- function(cod) {
  arq <- file.path(raiz, "0-raw", ARQ_1A[[cod]])
  d <- read_excel(arq, SHEET_TIPO, col_names = FALSE, skip = 2)
  tibble(especie = limpa_esp(d[[1]]), tipo = str_squish(as.character(d[[4]]))) %>%
    filter(!is.na(especie), especie != "", !is.na(tipo), tipo != "",
           !tipo %in% c("NI", "M", "NF", "Tipo")) %>%
    mutate(tipo = case_when(
      str_detect(tipo, regex("Rec\\.?\\s*APC|Recobrimento\\s*APC", ignore_case = TRUE)) ~ "Recobrimento APC",
      str_detect(tipo, regex("Div\\.?\\s*APC|Diversidade\\s*APC", ignore_case = TRUE)) ~ "Diversidade APC",
      str_detect(tipo, regex("^Rec\\b|Recobrimento", ignore_case = TRUE)) ~ "Recobrimento",
      str_detect(tipo, regex("^Div\\b|Diversidade", ignore_case = TRUE)) ~ "Diversidade",
      TRUE ~ "Outro"
    )) %>%
    distinct(especie, .keep_all = TRUE)
}

tipos <- bind_rows(ler_tipos("BH"), ler_tipos("ER")) %>% distinct(especie, .keep_all = TRUE)

PAL_TIPO <- c(
  "Recobrimento APC" = "#D55E00",
  "Diversidade APC"  = "#E69F00",
  "Recobrimento"     = "#0072B2",
  "Diversidade"      = "#56B4E9",
  "Outro"            = "#999999"
)

figura_fazenda <- function(cod, nome) {
  res <- readRDS(file.path(raiz, "saida", cod, "resultados.rds"))
  d <- res$individuos %>%
    filter(origem == "plantio") %>%
    mutate(especie = limpa_esp(especie)) %>%
    filter(!is.na(especie), especie != "") %>%
    left_join(tipos, by = "especie") %>%
    mutate(tipo = coalesce(tipo, "Outro")) %>%
    count(parcela, especie, tipo, name = "vivos_24m")

  # Ordem global das espécies por total de vivos (facetas usam free_y).
  ordem <- d %>% group_by(especie) %>% summarise(tot = sum(vivos_24m), .groups = "drop") %>%
    arrange(tot) %>% pull(especie)
  d <- d %>% mutate(
    especie = factor(especie, levels = ordem),
    parcela_f = factor(paste("Parcela", parcela), levels = paste("Parcela", sort(unique(parcela))))
  )

  n_parc <- n_distinct(d$parcela)
  ncol <- 4
  nrow <- ceiling(n_parc / ncol)

  p <- ggplot(d, aes(vivos_24m, especie, fill = tipo)) +
    geom_col(width = 0.72) +
    facet_wrap(~parcela_f, ncol = ncol, scales = "free_y") +
    scale_fill_manual(values = PAL_TIPO, name = "Tipo") +
    scale_x_continuous(breaks = pretty_breaks(3), expand = expansion(mult = c(0, 0.08))) +
    labs(
      title = paste0(nome, " — indivíduos vivos por espécie em cada parcela (~24 meses)"),
      subtitle = "Contagem de indivíduos de plantio vivos no inventário final. Todas as espécies presentes na parcela.",
      x = "Indivíduos vivos (~24 meses)", y = NULL
    ) +
    theme_bw(base_size = 8) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      plot.title = element_text(face = "bold", size = 12),
      plot.subtitle = element_text(size = 8.5, color = "#444444"),
      axis.text.y = element_text(face = "italic", size = 5.4),
      strip.text = element_text(face = "bold", size = 7.5)
    )

  altura <- max(9, nrow * 3.0)
  arq <- file.path(dir_figs, paste0("vivos_parcela_", cod, ".png"))
  ggsave(arq, p, width = 13.5, height = altura, dpi = 150, bg = "white", limitsize = FALSE)
  readr::write_csv(d %>% arrange(parcela, desc(vivos_24m)),
                   file.path(dir_figs, paste0("vivos_parcela_", cod, ".csv")), na = "")
  cat("Fazenda", cod, "- parcelas:", n_parc, "| arquivo:", basename(arq),
      "| altura(in):", round(altura, 1), "\n")
}

figura_fazenda("BH", "Belo Horizonte")
figura_fazenda("ER", "Entre Rios")
cat("Figuras em:", dir_figs, "\n")
