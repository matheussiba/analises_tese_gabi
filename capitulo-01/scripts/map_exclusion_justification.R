# Map free-text exclusion_justification to canonical codes (ref-criterios.csv)
# Used for rows with status_final == "no"

#' @param x Character vector of exclusion_justification values
#' @return Character vector of standardized codes (;-separated)
map_exclusion_justification <- function(x) {
  vapply(x, map_one_exclusion, character(1), USE.NAMES = FALSE)
}

map_one_exclusion <- function(raw) {
  if (is.na(raw) || !nzchar(trimws(raw))) return("REVISAR")

  raw <- trimws(as.character(raw))
  txt <- tolower(raw)
  codes <- character()

  add <- function(c) {
    if (!c %in% codes) codes <<- c(codes, c)
  }

  token_map <- c(
    "sig" = "SIG", "mod" = "Mod", "deq" = "DEQ",
    "pc" = "PC", "fm" = "FM", "mo" = "MO", "agrof" = "AGROF", "fp" = "FP",
    "es" = "ES", "solo" = "SOLO", "bgb" = "BGB", "degrad" = "DEGRAD",
    "bioma" = "bioma", "idioma" = "idioma",
    "dados insuf" = "dados_insuf", "tema" = "OUTRO",
    "cenários" = "cenarios", "cenarios" = "cenarios",
    "cenário" = "cenarios", "cenario" = "cenarios",
    "simulação" = "cenarios", "simulaçao" = "cenarios", "simulacao" = "cenarios",
    "modelagem" = "Mod", "somente sig e modelagem" = "SIG_MOD",
    "somente sig" = "SIG", "nao agb" = "NAO_AGB_AGC", "não tem agb ou agc" = "NAO_AGB_AGC"
  )

  # Short labels / codes already entered by reviewer
  if (nchar(raw) < 100 && !grepl("estudo|reporta|foca|realizado|avalia|artigo", txt)) {
    parts <- strsplit(raw, "\\s*[/;,]\\s*|\\s+e\\s+", perl = TRUE)[[1]]
    parts <- trimws(parts)
    parts <- parts[nzchar(parts)]
    parsed <- character()
    for (p in parts) {
      pl <- tolower(p)
      if (pl %in% names(token_map)) {
        if (identical(token_map[[pl]], "SIG_MOD")) {
          parsed <- c(parsed, "SIG", "Mod")
        } else {
          parsed <- c(parsed, token_map[[pl]])
        }
      } else if (grepl("^fm\\s*-", pl)) {
        parsed <- c(parsed, "FM")
      } else if (grepl("dados insuf", pl)) {
        parsed <- c(parsed, "dados_insuf")
      } else if (grepl("nao agb|não tem agb", pl)) {
        parsed <- c(parsed, "NAO_AGB_AGC")
      } else if (p %in% c("SIG", "Mod", "DEQ", "PC", "FM", "MO", "AGROF", "FP",
                           "ES", "SOLO", "BGB", "DEGRAD", "bioma", "idioma",
                           "NAO_AGB_AGC", "dados_insuf", "cenarios", "OUTRO",
                           "NAO_FT_FS", "REST", "REVISAR")) {
        parsed <- c(parsed, p)
      }
    }
    if (length(parsed)) return(paste(unique(parsed), collapse = "; "))
  }

  # Long-text rules (ref-criterios.csv exclusion criteria i–vii + REST)
  rules <- list(
    list("idioma", "idioma"),
    list("língua|lingua.*(portugu|espanhol|chin)", "idioma"),
    list("\\b(português|espanhol|chinês|chinese)\\b", "idioma"),
    list("temperad|temperate|mediterran|boreal|canadá|canada|washington|rhode|new hampshire|ontário|ontario|califórnia|california|platô de loess|loess plateau|hubbard brook|europa|europe|hokkaido|gansu", "bioma"),
    list("não é ft|nao é ft|não é fs|nao é fs|não é ft ou fs|gradiente altitudinal|floresta temperada|região temperada|regiao temperada", "NAO_FT_FS"),
    list("\\bbioma\\b", "bioma"),
    list("estudo não foi realizado em floresta tropical", "NAO_FT_FS"),
    list("revisão|revisao|meta.análise|meta analise|tese|monografia|capítulo de livro|capitulo de livro|lista de referências|apenas texto de introdução|duplicação de dados|mesma area do|mesma área do|dados secundários|dados secundarios|dados de outro|dados de terceiros|estudo secundário|estudos teóricos", "ES"),
    list("develop\\w* de equa|desenvolvimento de equa|calibração de equa|comparação de equações|equações alométricas genéricas|foco exclusivo na criacao de modelos|foco exclusivo na criação", "DEQ"),
    list("\\bdeq\\b", "DEQ"),
    list("estudo de cenário|estudos de cenário|cenarios|cenários|simulação|simulaçao|simulacao|puramente de construção/calibração", "cenarios"),
    list("\\bmodelagem\\b|\\bmodelo lidar\\b", "Mod"),
    list("\\bsig\\b|sensoriamento|gis|lidar|remot|drone|meta analise", "SIG"),
    list("agroflorest|\\bagrof\\b", "AGROF"),
    list("monocult|monocultivo|eucalipt|plantação comercial|plantacao comercial|pinus bungeana", "MO"),
    list("floresta manejada|managed forest|talhadia|short.rotation|\\bfm\\b", "FM"),
    list("\\bpc\\b|managed tropical|plantação|plantacao|reflorestamento artificial", "PC"),
    list("floresta primária|floresta primaria|old growth|fragmento|fragmentos florestais|\\bfp\\b", "FP"),
    list("pousio|slash.and.burn|shifting cultivation|fallow|lenha|fuelwood|agropecuário|debate: recupera", "REST"),
    list("não é rest|nao é rest|perfeito, mas não é rest|não houve restauração|sem evidências de restauração", "REST"),
    list("arborização urbana|espaços urbanos|econômico|economico|social|micorrizas|nutrientes e adubação|nucleação|supressão do plantio", "OUTRO"),
    list("solo|serapilheira|hojarasca|raízes|raizes|belowground|\\bbgb\\b|abaixo do solo|necromassa|woody debris", "SOLO"),
    list("degrad|furacão|fogo|eventos extremos|áreas degradadas|savana, mangue", "DEGRAD"),
    list("não reporta agb|nao reporta agb|não reporta dados de agb|ausência de dados de agb|sem agb|leaf biomass|não estima.*biomassa|não apresenta dados quantitativos de agb|não reporta dados quantitativos de agb|não reporta dados originais de agb|não avaliando o agb|estrutura.*sem.*agb|área basal.*sem|foca apenas em altura|foca estritamente em altura|foca apenas em índices|foca apenas na estrutura|foca apenas na riqueza|foca apenas em atributos|foca apenas na arquitetura|não reporta os valores de agb", "NAO_AGB_AGC"),
    list("dados de campo secundários.*não trazem.*carbono|potencial de usar essas espécies", "ES"),
    list("não tem agb|nao tem agb|não traz.*agb|nao traz.*agb|não traz estimativas", "NAO_AGB_AGC"),
    list("dados insuf|info insuficiente|não traz info suficiente|nao traz info suficiente|não separa|infos insuficientes|não houve campo|não tem dados de campo|nao tem dados de campo|tabela de dados isolada|generalizaram para um pixel", "dados_insuf"),
    list("outro foco|outro tema", "OUTRO")
  )

  for (r in rules) {
    if (grepl(r[[1]], txt, perl = TRUE, ignore.case = TRUE)) add(r[[2]])
  }

  if (!length(codes)) return("REVISAR")
  paste(codes, collapse = "; ")
}
