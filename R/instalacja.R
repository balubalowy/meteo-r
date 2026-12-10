# R/instalacja.R - Instalacja i weryfikacja wymaganych pakietów w środowisku R

zainstaluj_pakiety <- function() {
  wymagane <- c(
    "readr",
    "dplyr",
    "sf",
    "terra",
    "gstat",
    "ggplot2",
    "metR",
    "ggspatial",
    "scales",
    "rnaturalearth",
    "rnaturalearthdata"
  )
  
  brakujace <- wymagane[!wymagane %in% installed.packages()[, "Package"]]
  
  if (length(brakujace) > 0) {
    message("Instalacja brakujacych pakietow CRAN: ", paste(brakujace, collapse = ", "))
    install.packages(brakujace, repos = "https://cloud.r-project.org")
  }

  # Pakiet o wysokiej rozdzielczosci granic (znajduje sie w r-universe, poza glownym CRAN)
  if (!"rnaturalearthhires" %in% installed.packages()[, "Package"]) {
    message("Instalacja pakietu rnaturalearthhires z repozytorium r-universe...")
    install.packages("rnaturalearthhires", repos = "https://ropensci.r-universe.dev", type = "binary")
  }

  message("Wszystkie wymagane pakiety R sa zainstalowane.")
}
