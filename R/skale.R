# R/skale.R - Definicje palet barwnych i zakresow zgodnych w 100% z B-Meteo

pobierz_skale_parametru <- function(parametr, wartosci = NULL) {
  # 1. Dokladna skala B-Meteo dla temperatur (-40 do +40 st. C, krok co 5 st. C)
  kolory_temp_bmeteo <- c(
    "#f4c2f4", # -40 st. C: jasny roz
    "#e020e0", # -35 st. C: magenta
    "#8a2be2", # -30 st. C: fiolet
    "#4b0082", # -25 st. C: ciemny fiolet
    "#000080", # -20 st. C: granat
    "#0000ff", # -15 st. C: niebieski
    "#1e90ff", # -10 st. C: jasnoniebieski
    "#00ffff", # -5 st. C: cyan
    "#00fa9a", #  0 st. C: wiosenna zielen
    "#32cd32", #  5 st. C: jaskrawa zielen
    "#adff2f", # 10 st. C: zolto-zielony
    "#ffd700", # 15 st. C: zolty
    "#ffa500", # 20 st. C: pomaranczowy
    "#ff4500", # 25 st. C: ciemnopomaranczowy
    "#ff0000", # 30 st. C: czerwony
    "#8b0000", # 35 st. C: bordowy
    "#5c4033"  # 40 st. C: ciemny braz
  )

  palety <- list(
    temp = list(
      kolory = kolory_temp_bmeteo,
      zakres = c(-40, 40),
      breaks = seq(-40, 40, by = 5),
      tytul = "Temperatura powietrza (\u00B0C)",
      krok = 2,
      jednostka = "\u00B0C"
    ),
    grunt = list(
      kolory = kolory_temp_bmeteo,
      zakres = c(-40, 40),
      breaks = seq(-40, 40, by = 5),
      tytul = "Temperatura gruntu (\u00B0C)",
      krok = 2,
      jednostka = "\u00B0C"
    ),
    rosy = list(
      kolory = c("#0000FF", "#00BFFF", "#00FF7F", "#ADFF2F", "#FFD700", "#FF4500", "#FF0000", "#8B0000"),
      zakres = c(-10, 30),
      breaks = seq(-10, 30, by = 5),
      tytul = "Punkt rosy (\u00B0C)",
      krok = 2,
      jednostka = "\u00B0C"
    ),
    wilg = list(
      kolory = c("#FFD700", "#FF8C00", "#32CD32", "#1E90FF", "#00008B"),
      zakres = c(0, 100),
      breaks = seq(0, 100, by = 10),
      tytul = "Wilgotnosc wzgledna (%)",
      krok = 10,
      jednostka = "%"
    ),
    wiatr = list(
      kolory = c("#FFFFFF", "#C8FFFF", "#00FFFF", "#0088FF", "#0000CD", "#00C800", "#80FF00", "#FFFF00", "#FFD700", "#FFA500", "#FF4500", "#FF0000", "#800000"),
      zakres = c(0, 120),
      breaks = seq(0, 120, by = 20),
      tytul = "Porywy wiatru (km/h)",
      krok = 10,
      jednostka = "km/h"
    ),
    wiatr_sr = list(
      kolory = c("#FFFFFF", "#C8FFFF", "#00FFFF", "#0088FF", "#0000CD", "#00C800", "#80FF00", "#FFFF00", "#FFA500", "#FF4500", "#FF0000"),
      zakres = c(0, 80),
      breaks = seq(0, 80, by = 10),
      tytul = "Srednia predkosc wiatru (km/h)",
      krok = 5,
      jednostka = "km/h"
    ),
    cisnienie = list(
      kolory = c("#3b0764", "#991b1b", "#ea580c", "#eab308", "#22c55e", "#06b6d4", "#2563eb", "#1e1b4b", "#4338ca"),
      zakres = c(980, 1040),
      breaks = seq(980, 1040, by = 10),
      tytul = "Cisnienie zredukowane QFF (hPa)",
      krok = 2,
      jednostka = "hPa"
    ),
    lcl = list(
      kolory = c("#312e81", "#2563eb", "#06b6d4", "#10b981", "#eab308", "#f97316", "#ef4444", "#831843"),
      zakres = c(0, 3000),
      breaks = seq(0, 3000, by = 500),
      tytul = "Wysokosc podstawy chmur LCL (m)",
      krok = 250,
      jednostka = "m"
    ),
    snieg = list(
      kolory = c("#fdf2f8", "#fbcfe8", "#f472b6", "#ec4899", "#a855f7", "#7e22ce", "#581c87", "#2e0854"),
      zakres = c(0, 100),
      breaks = seq(0, 100, by = 10),
      tytul = "Pokrywa sniezna (cm)",
      krok = 5,
      jednostka = "cm"
    ),
    snieg_swiezy = list(
      kolory = c("#fdf2f8", "#fbcfe8", "#f472b6", "#ec4899", "#a855f7", "#581c87"),
      zakres = c(0, 50),
      breaks = seq(0, 50, by = 10),
      tytul = "Swiezy snieg (cm)",
      krok = 2,
      jednostka = "cm"
    )
  )

  def <- palety[[parametr]]
  if (is.null(def)) {
    min_v <- if (!is.null(wartosci) && length(wartosci) > 0) floor(min(wartosci, na.rm = TRUE)) else 0
    max_v <- if (!is.null(wartosci) && length(wartosci) > 0) ceiling(max(wartosci, na.rm = TRUE)) else 100
    if (min_v == max_v) max_v <- min_v + 10
    def <- list(
      kolory = c("#313695", "#74add1", "#ffffbf", "#fdae61", "#d73027"),
      zakres = c(min_v, max_v),
      breaks = scales::pretty_breaks(n = 6)(c(min_v, max_v)),
      tytul = paste("Parametr:", parametr),
      krok = 2,
      jednostka = ""
    )
  }

  def
}
