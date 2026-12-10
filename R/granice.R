# R/granice.R - Pobieranie i cache granic Polski i wojewodztw (EPSG:2180)

suppressPackageStartupMessages({
  library(sf)
  library(rnaturalearth)
})

pobierz_granice_polski <- function(katalog_cache = "dane") {
  plik_cache <- file.path(katalog_cache, "granice_pl_2180.rds")
  
  if (file.exists(plik_cache)) {
    return(readRDS(plik_cache))
  }
  
  if (!dir.exists(katalog_cache)) {
    dir.create(katalog_cache, recursive = TRUE)
  }

  wojewodztwa_wgs84 <- rnaturalearth::ne_states(country = "Poland", returnclass = "sf")
  wojewodztwa_2180  <- sf::st_transform(wojewodztwa_wgs84, crs = 2180)
  kraj_2180         <- sf::st_union(wojewodztwa_2180)

  wynik <- list(
    kraj = kraj_2180,
    wojewodztwa = wojewodztwa_2180
  )
  
  saveRDS(wynik, plik_cache)
  wynik
}
