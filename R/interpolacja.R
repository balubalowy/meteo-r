# R/interpolacja.R - Interpolacja przestrzenna IDW (odwrotna odleglosc) w ukladzie PUWG 1992

suppressPackageStartupMessages({
  library(sf)
  library(gstat)
  library(dplyr)
})

interpoluj_idw <- function(punkty_sf_2180, granica_kraj_2180, rozdzielczosc_m = 2500, idp = 2.0, max_sasiadow = 12) {
  if (nrow(punkty_sf_2180) < 3) {
    stop("Za malo punktow pomiarowych do interpolacji (wymagane min. 3).")
  }

  bbox <- sf::st_bbox(granica_kraj_2180)
  
  siatka_coords <- expand.grid(
    x = seq(bbox["xmin"] - 5000, bbox["xmax"] + 5000, by = rozdzielczosc_m),
    y = seq(bbox["ymin"] - 5000, bbox["ymax"] + 5000, by = rozdzielczosc_m)
  )
  
  siatka_sf <- sf::st_as_sf(siatka_coords, coords = c("x", "y"), crs = 2180)
  
  # Obliczenie odwazonej odwrotnosci odleglosci (IDW)
  idw_model <- gstat::gstat(
    formula = wartosc ~ 1,
    data = punkty_sf_2180,
    nmax = max_sasiadow,
    set = list(idp = idp)
  )
  
  pred <- predict(idw_model, newdata = siatka_sf, debug.level = 0)
  
  # Maska do obrysu terytorium Polski
  maska <- sf::st_intersects(pred, granica_kraj_2180, sparse = FALSE)[, 1]
  pred_kraj <- pred[maska, ]
  
  coords <- sf::st_coordinates(pred_kraj)
  data.frame(
    x = coords[, 1],
    y = coords[, 2],
    wartosc = pred_kraj$var1.pred
  )
}
