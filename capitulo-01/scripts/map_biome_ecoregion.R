# Spatial lookup of biome and ecoregion from coordinates (RESOLVE Ecoregions 2017)
# Shapefile: data/references/ecoregions2017/Ecoregions2017.shp

if (requireNamespace("sf", quietly = TRUE)) {
  options(sf_use_s2 = FALSE)
}

.eco_cache <- new.env(parent = emptyenv())

load_ecoregions <- function(path_shp) {
  if (exists("gdf", envir = .eco_cache)) return(.eco_cache$gdf)
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Package 'sf' is required. Install with install.packages('sf').")
  }
  .eco_cache$gdf <- sf::st_read(path_shp, quiet = TRUE)
  .eco_cache$gdf
}

#' Normalize lat/lon when values appear as lon, lat (e.g. -76, 5.5 for Colombia).
normalize_lat_lon <- function(a, b) {
  candidates <- list(c(a, b), c(b, a))
  valid <- Filter(function(p) abs(p[1]) <= 90 && abs(p[2]) <= 180, candidates)
  if (!length(valid)) return(NULL)
  if (length(valid) == 1) return(valid[[1]])
  if (abs(a) > abs(b) && abs(a) > 35) return(c(b, a))
  c(a, b)
}

#' Parse coordinate strings: "lat, lon" or multiple pairs separated by ";"
#' @param x Character vector
#' @return List of matrices with 2 columns (lat, lon) per element
parse_coordinates <- function(x) {
  lapply(x, function(s) {
    if (is.na(s) || !nzchar(trimws(s))) return(matrix(numeric(), ncol = 2))
    parts <- strsplit(as.character(s), ";", fixed = TRUE)[[1]]
    parts <- trimws(parts)
    parts <- parts[nzchar(parts)]
    out <- lapply(parts, function(p) {
      nums <- trimws(strsplit(gsub(",", " ", p, fixed = TRUE), "\\s+")[[1]])
      nums <- nums[nzchar(nums)]
      if (length(nums) < 2) return(NULL)
      c(lat = as.numeric(nums[1]), lon = as.numeric(nums[2]))
    })
    out <- out[!vapply(out, is.null, logical(1))]
    if (!length(out)) return(matrix(numeric(), ncol = 2))
    do.call(rbind, out)
  })
}

join_unique <- function(x, sep = "; ") {
  x <- unique(trimws(x))
  x <- x[nzchar(x)]
  if (!length(x)) return(NA_character_)
  paste(x, collapse = sep)
}

#' Lookup biome and ecoregion for one coordinate string
#' @param coords Character scalar
#' @param ecoregions sf object from load_ecoregions()
#' @return Named character vector biome, ecoregion
lookup_biome_ecoregion_one <- function(coords, ecoregions) {
  pts <- parse_coordinates(coords)[[1]]
  if (!nrow(pts)) return(c(biome = NA_character_, ecoregion = NA_character_))

  biomes <- character()
  ecoregs <- character()

  for (i in seq_len(nrow(pts))) {
    lat <- pts[i, "lat"]
    lon <- pts[i, "lon"]
    if (is.na(lat) || is.na(lon)) next
    pt <- sf::st_sfc(sf::st_point(c(lon, lat)), crs = 4326)
    pt <- sf::st_transform(pt, sf::st_crs(ecoregions))
    hit <- sf::st_within(pt, ecoregions)
    idx <- unlist(hit)[1]
    if (is.na(idx)) next
    biomes <- c(biomes, as.character(ecoregions$BIOME_NAME[idx]))
    ecoregs <- c(ecoregs, as.character(ecoregions$ECO_NAME[idx]))
  }

  c(
    biome = join_unique(biomes),
    ecoregion = join_unique(ecoregs)
  )
}

#' Vectorized lookup
#' @param coords Character vector of coordinate strings
#' @param path_shp Path to Ecoregions2017.shp
lookup_biome_ecoregion <- function(coords, path_shp) {
  ecoregions <- load_ecoregions(path_shp)
  res <- vapply(
    coords,
    function(c) {
      r <- lookup_biome_ecoregion_one(c, ecoregions)
      c(r["biome"], r["ecoregion"])
    },
    FUN.VALUE = c(NA_character_, NA_character_),
    USE.NAMES = FALSE
  )
  list(
    biome = res[1, ],
    ecoregion = res[2, ]
  )
}

#' Fill empty biome/ecoregion cells from coordinates (does not overwrite non-empty)
fill_biome_ecoregion <- function(dados, path_shp,
                                 status_col = "status_final",
                                 coords_col = "coordinates (decimal degree)",
                                 biome_col = "biome",
                                 ecoregion_col = "ecoregion") {
  is_yes <- tolower(trimws(dados[[status_col]])) == "yes"
  is_empty <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

  need <- is_yes & (
    is_empty(dados[[biome_col]]) | is_empty(dados[[ecoregion_col]])
  )
  need <- need & !is_empty(dados[[coords_col]])

  if (!sum(need)) return(dados)

  looked <- lookup_biome_ecoregion(dados[[coords_col]][need], path_shp)

  idx <- which(need)
  for (j in seq_along(idx)) {
    i <- idx[j]
    if (is_empty(dados[[biome_col]][i]) && !is.na(looked$biome[j])) {
      dados[[biome_col]][i] <- looked$biome[j]
    }
    if (is_empty(dados[[ecoregion_col]][i]) && !is.na(looked$ecoregion[j])) {
      dados[[ecoregion_col]][i] <- looked$ecoregion[j]
    }
  }
  dados
}
