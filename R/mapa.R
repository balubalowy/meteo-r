# R/mapa.R - Generowanie publikacyjnej mapy meteorologicznej z uzyciem ggplot2 i metR
# Zgodny w 100% z B-Meteo, obsluguje horyzonty czasowe, podtytuly i wyroznienie ekstremow stacyjnych.

suppressPackageStartupMessages({
  library(ggplot2)
  library(sf)
  library(metR)
  library(ggspatial)
  library(scales)
})

formatuj_znacznik_czasu <- function(iso_str) {
  if (is.null(iso_str) || is.na(iso_str) || nchar(iso_str) < 10) return(list(data = "", time_utc = "", full = ""))
  dt <- tryCatch(as.POSIXct(iso_str, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), error = function(e) NA)
  if (is.na(dt)) dt <- tryCatch(as.POSIXct(iso_str, tz = "UTC"), error = function(e) NA)
  if (is.na(dt)) return(list(data = "", time_utc = iso_str, full = iso_str))
  
  list(
    data = format(dt, "%d.%m.%Y"),
    time_utc = format(dt, "%H:%M UTC"),
    full = format(dt, "%d.%m.%Y %H:%M UTC")
  )
}

stworz_mape_synoptyczna <- function(dane_wczytane, idw_df, granice, rozdzielczosc_krok = NULL) {
  parametr <- dane_wczytane$parametr
  punkty   <- dane_wczytane$sf_2180
  skala    <- pobierz_skale_parametru(parametr, idw_df$wartosc)
  
  krok_izolinii <- if (!is.null(rozdzielczosc_krok)) rozdzielczosc_krok else skala$krok

  # Wspolrzedne punktow stacji w PUWG 1992
  coords_punkty <- sf::st_coordinates(punkty)
  df_punkty <- punkty %>%
    sf::st_drop_geometry() %>%
    dplyr::mutate(
      x = coords_punkty[, 1],
      y = coords_punkty[, 2],
      kierunek = if ("kierunek_deg" %in% names(.)) kierunek_deg else NA_real_,
      etykieta = sprintf("%.1f", wartosc)
    )

  # Przygotowanie wektorow wiatru (dla porywow i predkosci sredniej)
  czy_wiatr <- parametr %in% c("wiatr", "wiatr_sr")
  df_wiatr <- NULL
  if (czy_wiatr) {
    df_wiatr <- df_punkty %>%
      dplyr::filter(!is.na(kierunek), wartosc > 2) %>%
      dplyr::mutate(
        rad = kierunek * pi / 180,
        dlugosc = 13500, # 13.5 km w ukladzie PUWG 1992
        # Wektor wskazuje kierunek W KTORY wieje wiatr (zgodnie z ruchem powietrza)
        x_end = x - sin(rad) * dlugosc,
        y_end = y - cos(rad) * dlugosc
      )
  }

  # 1. Dynamiczny tytul w zaleznosci od typu agregacji
  tytul_bazowy <- skala$tytul
  tytul_mapy <- if (dane_wczytane$typ_danych == "MINIMUM") {
    paste0("Minimalna ", tolower(tytul_bazowy))
  } else if (dane_wczytane$typ_danych == "MAKSIMUM") {
    paste0("Maksymalna ", tolower(tytul_bazowy))
  } else if (dane_wczytane$typ_danych == "TREND") {
    paste0("Trend: ", tytul_bazowy, "/h")
  } else {
    tytul_bazowy
  }

  # 2. Zakres czasowy i podtytul
  t_od <- formatuj_znacznik_czasu(dane_wczytane$czas_od_utc)
  t_do <- formatuj_znacznik_czasu(dane_wczytane$czas_do_utc)
  if (nchar(t_do$full) == 0 && nchar(dane_wczytane$czas_utc) > 0) {
    t_do <- formatuj_znacznik_czasu(dane_wczytane$czas_utc)
  }

  tekst_czas <- if (dane_wczytane$typ_danych == "MINIMUM") {
    sprintf("Minimum z 5h  |  %s %s – %s", t_do$data, t_od$time_utc, t_do$time_utc)
  } else if (dane_wczytane$typ_danych == "MAKSIMUM") {
    sprintf("Maksimum z 5h  |  %s %s – %s", t_do$data, t_od$time_utc, t_do$time_utc)
  } else if (dane_wczytane$typ_danych == "TREND") {
    sprintf("Trend (%s)  |  %s %s – %s", dane_wczytane$horyzont, t_do$data, t_od$time_utc, t_do$time_utc)
  } else {
    sprintf("Stan na: %s", if (nchar(t_do$full) > 0) t_do$full else dane_wczytane$czas_utc)
  }

  # Ekstrema stacyjne do podtytulu
  ekst <- dane_wczytane$ekstrema
  jedn <- skala$jednostka
  tekst_ekstrema <- if (!is.null(ekst) && !is.na(ekst$min_wartosc) && !is.na(ekst$max_wartosc)) {
    sprintf("Min: %.1f %s (%s)    •    Maks: %.1f %s (%s)",
            ekst$min_wartosc, jedn, ekst$min_nazwa,
            ekst$max_wartosc, jedn, ekst$max_nazwa)
  } else {
    ""
  }

  podtytul_mapy <- if (nchar(tekst_ekstrema) > 0) {
    paste0(tekst_czas, "\n", tekst_ekstrema)
  } else {
    tekst_czas
  }

  # 3. Zrodlo danych w prawym dolnym rogu
  tekst_zrodla <- if (grepl("RR", dane_wczytane$zrodlo, ignore.case = TRUE)) {
    "Źródło danych: IMGW / R.R."
  } else {
    "Źródło danych: IMGW"
  }

  # 4. Przygotowanie punktow ekstremow do wyroznienia na mapie
  df_ekstrema <- NULL
  if (!is.null(ekst) && !is.na(ekst$min_lat) && !is.na(ekst$max_lat)) {
    sf_ekstr_wgs84 <- sf::st_as_sf(
      data.frame(
        typ = c("MIN", "MAKS"),
        wartosc = c(ekst$min_wartosc, ekst$max_wartosc),
        nazwa = c(ekst$min_nazwa, ekst$max_nazwa),
        lon = c(ekst$min_lon, ekst$max_lon),
        lat = c(ekst$min_lat, ekst$max_lat)
      ),
      coords = c("lon", "lat"),
      crs = 4326
    )
    sf_ekstr_2180 <- sf::st_transform(sf_ekstr_wgs84, crs = 2180)
    coords_e <- sf::st_coordinates(sf_ekstr_2180)
    df_ekstrema <- sf_ekstr_2180 %>%
      sf::st_drop_geometry() %>%
      dplyr::mutate(
        x = coords_e[, 1],
        y = coords_e[, 2],
        kolor = ifelse(typ == "MIN", "#0044ff", "#cc0000"),
        etykieta = sprintf("%s: %.1f (%s)", typ, wartosc, nazwa)
      )
  }

  p <- ggplot() +
    # 1. Ciagle pole interpolacji IDW
    geom_raster(
      data = idw_df,
      aes(x = x, y = y, fill = wartosc),
      interpolate = TRUE
    ) +
    # 2. Paleta barwna zgodna w 100% z serwisem B-Meteo
    scale_fill_gradientn(
      colours = skala$kolory,
      limits  = skala$zakres,
      breaks  = skala$breaks,
      oob     = scales::squish,
      guide   = guide_colorbar(
        title = NULL,
        barwidth = unit(22, "lines"),
        barheight = unit(0.75, "lines"),
        ticks = TRUE,
        ticks.colour = "black",
        ticks.linewidth = 0.6,
        frame.colour = "black",
        frame.linewidth = 0.6
      )
    ) +
    # 3. Izolinie z krokiem dopasowanym do parametru
    metR::geom_contour2(
      data = idw_df,
      aes(x = x, y = y, z = wartosc),
      binwidth = krok_izolinii,
      color = "black",
      alpha = 0.40,
      linewidth = 0.35
    ) +
    # 4. Etykiety tekstowe w liniach izolinii
    metR::geom_text_contour(
      data = idw_df,
      aes(x = x, y = y, z = wartosc),
      binwidth = krok_izolinii,
      stroke = 0.2,
      stroke.color = "white",
      color = "black",
      size = 2.8,
      skip = 1,
      check_overlap = TRUE
    ) +
    # 5. Granice wojewodztw i kraju
    geom_sf(data = granice$wojewodztwa, fill = NA, color = "gray25", linewidth = 0.3) +
    geom_sf(data = granice$kraj, fill = NA, color = "black", linewidth = 0.7)

  # 5b. Czytelne strzalki kierunku wiatru pod etykietami stacji
  if (czy_wiatr && !is.null(df_wiatr) && nrow(df_wiatr) > 0) {
    p <- p +
      geom_segment(
        data = df_wiatr,
        aes(x = x, y = y, xend = x_end, yend = y_end),
        arrow = grid::arrow(angle = 20, length = unit(0.10, "inches"), type = "closed"),
        color = "gray15",
        alpha = 0.75,
        linewidth = 0.50
      )
  }

  p <- p +
    # 6. Punkty stacji pomiarowych
    geom_point(
      data = df_punkty,
      aes(x = x, y = y),
      color = "white",
      fill = "black",
      shape = 21,
      size = 2.2,
      stroke = 0.6
    ) +
    geom_text(
      data = df_punkty,
      aes(x = x, y = y, label = etykieta),
      size = 2.3,
      fontface = "bold",
      color = "black",
      vjust = -0.9,
      check_overlap = TRUE
    )

  # 6b. Wyrazne zaznaczenie i etykiety stacji ekstremow (gdzie najnizsza i gdzie najwyzsza)
  if (!is.null(df_ekstrema) && nrow(df_ekstrema) > 0) {
    p <- p +
      geom_point(
        data = df_ekstrema,
        aes(x = x, y = y),
        color = df_ekstrema$kolor,
        fill = NA,
        shape = 21,
        size = 5.0,
        stroke = 1.6
      ) +
      geom_label(
        data = df_ekstrema,
        aes(x = x, y = y, label = etykieta),
        color = df_ekstrema$kolor,
        fill = alpha("white", 0.90),
        size = 2.7,
        fontface = "bold",
        label.padding = unit(0.2, "lines"),
        label.r = unit(0.15, "lines"),
        vjust = ifelse(df_ekstrema$typ == "MIN", 2.2, -1.4),
        check_overlap = FALSE
      )
  }

  p <- p +
    # 7. Elementy kartograficzne: podzialka w lewym dolnym rogu
    ggspatial::annotation_scale(
      location = "bl",
      width_hint = 0.22,
      style = "ticks",
      text_cex = 0.75
    ) +
    ggspatial::annotation_north_arrow(
      location = "tl",
      which_north = "grid",
      style = ggspatial::north_arrow_fancy_orienteering(text_size = 8),
      height = unit(1.2, "cm"),
      width = unit(1.2, "cm")
    ) +
    coord_sf(crs = 2180, datum = NA) +
    labs(
      title = tytul_mapy,
      subtitle = podtytul_mapy,
      caption = tekst_zrodla
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 15, hjust = 0.5, margin = margin(t = 6, b = 4)),
      plot.subtitle = element_text(size = 9.5, color = "gray25", hjust = 0.5, lineheight = 1.25, margin = margin(b = 8)),
      plot.caption = element_text(color = "gray20", size = 9, hjust = 1, face = "bold", margin = margin(t = 6, r = 10)),
      legend.position = "bottom",
      legend.text = element_text(size = 8.5, color = "black", face = "bold"),
      legend.margin = margin(t = 6, b = 4),
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "#f8fafc", color = NA)
    )

  p
}
