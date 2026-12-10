# main.R - Glowny skrypt generowania map meteorologicznych z eksportow CSV B-Mapy
# Przetwarza wszystkie pliki CSV w katalogu 'dane/' oraz wszystkie zawarte w nich parametry.

options(warn = -1)

# 1. Sprawdzenie instalacji pakietow
source("R/instalacja.R")
zainstaluj_pakiety()

source("R/wczytaj.R")
source("R/granice.R")
source("R/skale.R")
source("R/interpolacja.R")
source("R/mapa.R")

# 2. Wybor plikow CSV (z argumentu wiersza polecen lub wszystkie pliki z katalogu dane/)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 0) {
  pliki_csv <- args
} else {
  pliki_csv <- list.files("dane", pattern = "\\.csv$", full.names = TRUE)
  if (length(pliki_csv) == 0) {
    stop("Brak plikow CSV w katalogu 'dane/'. Wyeksportuj dane z B-Mapy i umiesc plik w 'dane/'.")
  }
}

message("Pobieranie/wczytywanie granic administracyjnych Polski...")
granice <- pobierz_granice_polski("dane")

if (!dir.exists("wyniki")) dir.create("wyniki", recursive = TRUE)

liczba_wygenerowanych <- 0

for (plik_csv in pliki_csv) {
  nazwa_baza <- tools::file_path_sans_ext(basename(plik_csv))
  parametry <- pobierz_parametry_pliku(plik_csv)
  
  if (length(parametry) == 0) {
    message("Pominieto pusty plik: ", plik_csv)
    next
  }
  
  message("\n--- Przetwarzanie pliku: ", basename(plik_csv), " (znaleziono parametrow: ", length(parametry), ") ---")
  
  for (par in parametry) {
    nazwa_wyjscie <- if (length(parametry) == 1 && grepl(par, nazwa_baza)) {
      paste0(nazwa_baza, ".png")
    } else {
      paste0(nazwa_baza, "_", par, ".png")
    }
    
    plik_wyjscie <- file.path("wyniki", nazwa_wyjscie)
    message("-> Renderowanie parametru: ", par, " -> ", nazwa_wyjscie)
    
    tryCatch({
      dane <- wczytaj_dane_bmapa(plik_csv, parametr_filtr = par)
      
      if (nrow(dane$sf_2180) < 3) {
        message("   Pominieto ", par, " - zbyt malo punktow (min. 3).")
        next
      }
      
      idw_df <- interpoluj_idw(dane$sf_2180, granice$kraj, rozdzielczosc_m = 2500)
      mapa_plot <- stworz_mape_synoptyczna(dane, idw_df, granice)
      
      # Zapis do pliku PNG z zabezpieczeniem przed blokada pliku w przegladarce zdjec Windows
      zapisano <- FALSE
      tryCatch({
        if (file.exists(plik_wyjscie)) file.remove(plik_wyjscie)
      }, error = function(e) NULL)

      tryCatch({
        ggplot2::ggsave(
          filename = plik_wyjscie,
          plot = mapa_plot,
          width = 10,
          height = 8.5,
          dpi = 300,
          bg = "white"
        )
        zapisano <- TRUE
      }, error = function(e) {
        # Fallback w przypadku otwartego pliku w Windows Photos / Paint
        plik_alt <- file.path("wyniki", paste0(tools::file_path_sans_ext(nazwa_wyjscie), "_odswiezony.png"))
        ggplot2::ggsave(
          filename = plik_alt,
          plot = mapa_plot,
          width = 10,
          height = 8.5,
          dpi = 300,
          bg = "white"
        )
        plik_wyjscie <<- plik_alt
        zapisano <- TRUE
      })

      if (zapisano) {
        liczba_wygenerowanych <- liczba_wygenerowanych + 1
        message("   Zapisano: ", plik_wyjscie)
      }
    }, error = function(e) {
      message("   Blad przetwarzania parametru ", par, ": ", conditionMessage(e))
    })
  }
}

message("\nZakonczono pomyslnie. Wygenerowano lacznie map: ", liczba_wygenerowanych, " w katalogu 'wyniki/'.")
