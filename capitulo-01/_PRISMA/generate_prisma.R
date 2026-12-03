# Gera o fluxograma PRISMA 2020 a partir de prisma_new.csv
# usando o codigo-fonte do pacote PRISMA2020 (sem precisar instalar o pacote inteiro).

pkg_dir <- "G:/My Drive/PHD/05-Projetos/260319-Gabi-RevSist/PRISMA/PRISMA2020-github/R"
out_dir <- "G:/My Drive/PHD/05-Projetos/260319-Gabi-RevSist/PRISMA"
csv_path <- file.path(out_dir, "prisma_new.csv")

files <- c(
  "PRISMA_format.R",
  "PRISMA_default_or_csv.R",
  "PRISMA_get.R",
  "PRISMA_add_hyperlink.R",
  "PRISMA_insert_js.R",
  "PRISMA_interactive.R",
  "PRISMA_calc_filetype.R",
  "PRISMA_gen_tmp_svg.R",
  "PRISMA_data.R",
  "PRISMA_flowdiagram.R",
  "PRISMA_save.R"
)
for (f in files) {
  source(file.path(pkg_dir, f))
}

# Corrige PRISMA_gen_tmp_svg_(): a versao original chama
# htmlwidgets::saveWidget() sem selfcontained = FALSE, o que exige o
# Pandoc (nao instalado nesta maquina). Aqui usamos a mesma logica do
# pacote, apenas evitando a exigencia do Pandoc.
PRISMA_gen_tmp_svg_ <- function(obj) { #nolint
  tmpfilehtml <- tempfile(
    pattern = "PRISMA2020_",
    tmpdir = tempdir(),
    fileext = ".html"
  )
  tmpfilesvg <- tempfile(
    pattern = "PRISMA2020_",
    tmpdir = tempdir(),
    fileext = ".svg"
  )
  htmlwidgets::saveWidget(
    obj,
    file = tmpfilehtml,
    selfcontained = FALSE
  )
  htmldata <- xml2::read_html(tmpfilehtml)
  js <- xml2::xml_text(
    xml2::xml_find_first(
      htmldata,
      '//div[contains(@class, "grViz")]//following-sibling::script'
    )
  )
  svg <- DiagrammeRsvg::export_svg(obj)
  svg <- xml2::read_xml(svg)
  jsnode <- stringr::str_split(
    stringr::str_remove_all(
      stringr::str_match(
        js, "const nodeMap = new Map\\(\\[(.*)\\]\\);"
      )[1, 2],
      "\\[|\"|]"
    ),
    ",\\s",
    simplify = TRUE
  )
  len <- length(jsnode)
  for (i in 1:len) {
    matsp <- stringr::str_split_fixed(jsnode[i], ",", 2)
    namespace <- xml2::xml_ns(svg)
    xml_text_node <- xml2::xml_find_first(
      svg,
      paste0('//d1:g[@id="', matsp[, 1], '"]//d1:text'),
      namespace
    )
    attr_x <- xml2::xml_attr(xml_text_node, "x")
    attr_y <- xml2::xml_attr(xml_text_node, "y")
    xml2::xml_attr(xml_text_node, "x") <- as.double(attr_y) * -1
    xml2::xml_attr(xml_text_node, "y") <- as.double(attr_x) + 2
    xml2::xml_attr(xml_text_node, "transform") <- "rotate(-90)"
    xml2::xml_text(xml_text_node) <- matsp[, 2]
  }
  xml2::write_xml(svg, file = tmpfilesvg)
  tmpfilesvg
}

raw <- read.csv(csv_path, stringsAsFactors = FALSE)

# O template nao contem linhas de meta-analise; o PRISMA_data() do pacote
# tem um bug que quebra quando essas linhas estao totalmente ausentes.
# Adicionamos linhas "vazias" (n = 0) para evitar o erro, sem afetar o
# resultado, ja que passamos meta_analysis = FALSE explicitamente abaixo.
extra_rows <- data.frame(
  data = c("total_studies_ma", "total_reports_ma"),
  node = c("", ""),
  box = c("", ""),
  description = c("", ""),
  boxtext = c(
    "Total studies included in meta-analysis",
    "Reports of total included studies in meta-analysis"
  ),
  tooltips = c("", ""),
  url = c("", ""),
  n = c("0", "0"),
  stringsAsFactors = FALSE
)
raw <- rbind(raw, extra_rows)

data <- PRISMA_data(raw)

plot <- PRISMA_flowdiagram(
  data,
  fontsize = 12,
  font = "Helvetica",
  interactive = TRUE,
  previous = FALSE,
  other = TRUE,
  detail_databases = TRUE,
  detail_registers = FALSE,
  meta_analysis = FALSE,
  side_boxes = TRUE
)

png_file <- file.path(out_dir, "prisma_flowdiagram.png")
pdf_file <- file.path(out_dir, "prisma_flowdiagram.pdf")
svg_file <- file.path(out_dir, "prisma_flowdiagram.svg")
html_file <- file.path(out_dir, "prisma_flowdiagram.html")

# O rendering via V8/rsvg pode falhar de forma intermitente (ex.: erro
# "object 'P' not found") por causas externas (antivirus, indexacao do
# Google Drive, etc). Uma nova tentativa quase sempre resolve.
save_with_retry <- function(..., tries = 3) {
  for (attempt in seq_len(tries)) {
    result <- tryCatch(PRISMA_save(...), error = function(e) e)
    if (!inherits(result, "error")) {
      return(result)
    }
    if (attempt == tries) stop(result)
    Sys.sleep(1)
  }
}

save_with_retry(plot, filename = png_file, filetype = "PNG", overwrite = TRUE, width = 2400)
save_with_retry(plot, filename = pdf_file, filetype = "PDF", overwrite = TRUE)
save_with_retry(plot, filename = svg_file, filetype = "SVG", overwrite = TRUE)

# Exportamos o HTML interativo diretamente (selfcontained = FALSE) para
# evitar a exigencia do Pandoc usada por PRISMA_save() no formato HTML.
if (file.exists(html_file)) file.remove(html_file)
htmlwidgets::saveWidget(
  plot,
  file = html_file,
  selfcontained = FALSE,
  title = "PRISMA2020 Flowdiagram"
)

cat("OK - arquivos gerados em:\n")
cat(png_file, "\n")
cat(pdf_file, "\n")
cat(svg_file, "\n")
cat(html_file, "\n")
