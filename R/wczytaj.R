# R/wczytaj.R - Wczytywanie i walidacja danych wyeksportowanych z B-Mapy

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(sf)
})

# Slownik glownych stacji synoptycznych IMGW do dopasowania nazw w przypadku pustych pol w starszych CSV
KATALOG_STACJI_IMGW <- data.frame(
  kod  = c("12001","12100","12105","12115","12120","12125","12135","12145","12155","12160","12185","12200","12205","12210","12230","12235","12250","12270","12272","12280","12285","12295","12300","12310","12330","12345","12358","12375","12385","12399","12400","12415","12418","12424","12425","12435","12455","12465","12469","12472","12485","12488","12495","12497","12500","12510","12520","12530","12540","12550","12560","12566","12570","12575","12580","12585","12595","12600","12605","12625","12650","12660","12670","12680","12690","12695"),
  nazwa = c("Platforma","Kołobrzeg","Koszalin","Ustka","Łeba","Hel","Gdańsk-Rębiechowo","Elbląg-Milejewo","Olsztyn","Mikołajki","Suwałki","Świnoujście","Szczecin-Dąbie","Resko","Piła","Bydgoszcz","Toruń","Mława","Płońsk","Łomża","Białystok","Białystok-Krywlany","Gorzów Wlkp.","Słubice","Poznań-Ławica","Koło","Płock","Warszawa-Okęcie","Siedlce","Biała Podlaska","Zielona Góra","Legnica","Leszno","Wrocław-Strachowice","Wrocław","Kalisz","Wieluń","Łódź-Lublinek","Skierniewice","Kozienice","Radom-Sadków","Dęblin","Lublin-Radawiec","Włodawa","Jelenia Góra","Śnieżka","Kłodzko","Opole","Racibórz","Częstochowa","Katowice-Muchowiec","Kraków-Balice","Kielce-Suków","Tarnów","Rzeszów-Jasionka","Zamość","Przemyśl","Bielsko-Biała","Żywiec","Zakopane","Kasprowy Wierch","Nowy Sącz","Krosno","Lesko","Ustrzyki Dolne","Ustrzyki Górne"),
  lat  = c(55.40, 54.18, 54.20, 54.58, 54.75, 54.60, 54.38, 54.17, 53.78, 53.78, 54.10, 53.92, 53.40, 53.77, 53.13, 53.10, 53.03, 53.12, 52.63, 53.18, 53.13, 53.10, 52.73, 52.35, 52.42, 52.20, 52.55, 52.17, 52.17, 52.03, 51.93, 51.20, 51.83, 51.10, 51.13, 51.78, 51.22, 51.73, 51.97, 51.55, 51.42, 51.55, 51.22, 51.55, 50.90, 50.73, 50.43, 50.67, 50.08, 50.82, 50.23, 50.08, 50.80, 50.03, 50.12, 50.70, 49.80, 49.80, 49.68, 49.30, 49.23, 49.62, 49.68, 49.47, 49.43, 49.15),
  lon  = c(18.15, 16.18, 16.18, 16.85, 17.53, 18.80, 18.47, 19.43, 20.48, 21.57, 22.93, 14.23, 14.62, 15.40, 16.75, 18.00, 18.60, 20.37, 20.38, 22.05, 22.50, 23.17, 15.23, 14.60, 16.83, 18.67, 19.68, 20.97, 22.25, 23.13, 15.53, 16.17, 16.53, 16.88, 17.03, 18.08, 18.57, 19.40, 20.15, 21.57, 21.20, 21.87, 22.40, 23.53, 15.80, 15.73, 16.65, 17.95, 18.20, 19.10, 19.03, 19.80, 20.70, 20.98, 22.05, 23.25, 22.77, 19.00, 19.20, 19.97, 19.98, 20.70, 21.77, 22.33, 22.58, 22.65),
  stringsAsFactors = FALSE
)

znajdz_najblizsza_stacje <- function(lat, lon) {
  if (is.na(lat) || is.na(lon)) return("")
  dists <- (KATALOG_STACJI_IMGW$lat - lat)^2 + (KATALOG_STACJI_IMGW$lon - lon)^2
  idx <- which.min(dists)
  if (length(idx) > 0 && sqrt(dists[idx]) < 0.28) { # ~25-30 km
    KATALOG_STACJI_IMGW$nazwa[idx]
  } else {
    sprintf("%.2f°N, %.2f°E", lat, lon)
  }
}

pobierz_parametry_pliku <- function(sciezka_csv) {
  if (!file.exists(sciezka_csv)) return(character(0))
  df <- readr::read_csv(
    sciezka_csv,
    col_select = dplyr::any_of(c("parametr")),
    col_types = readr::cols(parametr = readr::col_character()),
    show_col_types = FALSE
  )
  unique(na.omit(df$parametr))
}

wczytaj_dane_bmapa <- function(sciezka_csv, parametr_filtr = NULL, tylko_odczyty = FALSE) {
  if (!file.exists(sciezka_csv)) {
    stop("Podany plik CSV nie istnieje: ", sciezka_csv)
  }

  df <- readr::read_csv(
    sciezka_csv,
    col_types = readr::cols(
      id_stacji = readr::col_character(),
      nazwa = readr::col_character(),
      lat = readr::col_double(),
      lon = readr::col_double(),
      parametr = readr::col_character(),
      wartosc = readr::col_double(),
      jednostka = readr::col_character(),
      typ_danych = readr::col_character(),
      horyzont = readr::col_character(),
      czas_od_utc = readr::col_character(),
      czas_do_utc = readr::col_character(),
      czas_utc = readr::col_character(),
      kierunek_deg = readr::col_double(),
      zrodlo = readr::col_character(),
      typ = readr::col_character()
    ),
    show_col_types = FALSE
  )

  if (nrow(df) == 0) {
    stop("Plik CSV jest pusty.")
  }

  # Filtrowanie parametru, jesli wyeksportowano plik zbiorczy (wszystkie parametry)
  if (!is.null(parametr_filtr)) {
    df <- df %>% dplyr::filter(parametr == parametr_filtr)
    if (nrow(df) == 0) {
      stop("Brak rekordow dla parametru: ", parametr_filtr)
    }
  } else {
    parametr_filtr <- df$parametr[1]
    df <- df %>% dplyr::filter(parametr == parametr_filtr)
  }

  # Opcjonalne odrzucenie punktow dopelnienia modelem ICON
  if (tylko_odczyty) {
    df <- df %>% dplyr::filter(typ == "ODCZYT")
  }

  # Odrzucenie rekordow z brakujacymi wspolrzednymi lub wartoscia
  df <- df %>% dplyr::filter(!is.na(lat), !is.na(lon), !is.na(wartosc))

  # Wykrywanie typu danych i horyzontu (kompatybilnosc wsteczna ze starszymi plikami CSV)
  nazwa_pliku <- basename(sciezka_csv)
  typ_danych <- if ("typ_danych" %in% names(df) && !is.na(df$typ_danych[1]) && nchar(df$typ_danych[1]) > 0) {
    toupper(df$typ_danych[1])
  } else if (grepl("min", nazwa_pliku, ignore.case = TRUE)) {
    "MINIMUM"
  } else if (grepl("max", nazwa_pliku, ignore.case = TRUE)) {
    "MAKSIMUM"
  } else if (grepl("trend", nazwa_pliku, ignore.case = TRUE)) {
    "TREND"
  } else {
    "AKTUALNE"
  }

  horyzont <- if ("horyzont" %in% names(df) && !is.na(df$horyzont[1])) df$horyzont[1] else "teraz"
  czas_od  <- if ("czas_od_utc" %in% names(df) && !is.na(df$czas_od_utc[1])) df$czas_od_utc[1] else ""
  czas_do  <- if ("czas_do_utc" %in% names(df) && !is.na(df$czas_do_utc[1])) df$czas_do_utc[1] else ""
  czas_probki <- if ("czas_utc" %in% names(df) && !is.na(df$czas_utc[1]) && nchar(df$czas_utc[1]) > 0) df$czas_utc[1] else czas_do

  # Jesli czas jest pusty, wyciagnij go z nazwy pliku (np. bmapa_grunt_20261015T0701Z.csv)
  if (nchar(czas_probki) == 0) {
    m <- regexec("(\\d{4})(\\d{2})(\\d{2})T(\\d{2})(\\d{2})Z", nazwa_pliku)
    matches <- regmatches(nazwa_pliku, m)[[1]]
    if (length(matches) >= 6) {
      czas_probki <- sprintf("%s-%s-%sT%s:%s:00Z", matches[2], matches[3], matches[4], matches[5], matches[6])
      if (nchar(czas_do) == 0) czas_do <- czas_probki
    }
  }

  # Wyznaczenie ekstremow stacyjnych (najwyzsza i najnizsza wartosc wraz ze stacjami)
  stacja_min <- df %>% dplyr::slice_min(wartosc, n = 1, with_ties = FALSE)
  stacja_max <- df %>% dplyr::slice_max(wartosc, n = 1, with_ties = FALSE)

  # Sprawdzenie czy nazwy stacji nie sa puste / NA; jesli tak, uzupelnij ze slownika
  min_n <- if (!is.na(stacja_min$nazwa) && nchar(stacja_min$nazwa) > 0) stacja_min$nazwa else ""
  if (nchar(min_n) == 0 && !is.na(stacja_min$id_stacji) && nchar(stacja_min$id_stacji) > 0) min_n <- stacja_min$id_stacji
  if (nchar(min_n) == 0 || min_n == "NA") min_n <- znajdz_najblizsza_stacje(stacja_min$lat, stacja_min$lon)

  max_n <- if (!is.na(stacja_max$nazwa) && nchar(stacja_max$nazwa) > 0) stacja_max$nazwa else ""
  if (nchar(max_n) == 0 && !is.na(stacja_max$id_stacji) && nchar(stacja_max$id_stacji) > 0) max_n <- stacja_max$id_stacji
  if (nchar(max_n) == 0 || max_n == "NA") max_n <- znajdz_najblizsza_stacje(stacja_max$lat, stacja_max$lon)

  ekstrema <- list(
    min_wartosc = stacja_min$wartosc,
    min_nazwa   = min_n,
    min_lat     = stacja_min$lat,
    min_lon     = stacja_min$lon,
    max_wartosc = stacja_max$wartosc,
    max_nazwa   = max_n,
    max_lat     = stacja_max$lat,
    max_lon     = stacja_max$lon
  )

  # Obiekt przestrzenny w ukladzie WGS84 (EPSG:4326) oraz PUWG 1992 (EPSG:2180 - Polska)
  sf_wgs84 <- sf::st_as_sf(df, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
  sf_2180  <- sf::st_transform(sf_wgs84, crs = 2180)

  list(
    dane        = df,
    sf_wgs84    = sf_wgs84,
    sf_2180     = sf_2180,
    parametr    = parametr_filtr,
    jednostka   = df$jednostka[1],
    typ_danych  = typ_danych,
    horyzont    = horyzont,
    czas_od_utc = czas_od,
    czas_do_utc = czas_do,
    czas_utc    = czas_probki,
    zrodlo      = paste(unique(df$zrodlo), collapse = "/"),
    ekstrema    = ekstrema
  )
}
