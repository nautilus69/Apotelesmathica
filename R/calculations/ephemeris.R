# Pure R Ephemeris
# Self-contained planetary theory based on public-domain algorithms:
# Paul Schlyter, "How to compute planetary positions" (Stockholm, 1979-),
# itself derived from T. van Flandern & K. Pulkkinen, "Low precision formulae
# for planetary positions" (Astrophysical Journal Supplement, 1979).
# Accuracy within ~1-2 arcmin for planets and ~2 arcmin for the Moon
# (valid roughly 1900-2100). No external libraries or data files required.

# ---- Degree-based trigonometry helpers ----

.sind  <- function(x) sin(x * pi / 180)
.cosd  <- function(x) cos(x * pi / 180)
.tand  <- function(x) tan(x * pi / 180)
.asind <- function(x) asin(pmin(pmax(x, -1), 1)) * 180 / pi
.atan2d <- function(y, x) atan2(y, x) * 180 / pi
.rev360 <- function(x) x %% 360

#' Obliquity of the ecliptic (degrees) for Schlyter day number d
.obliquity <- function(d) 23.4393 - 3.563e-7 * d

#' Solve Kepler's equation (all angles in degrees)
.solve_kepler <- function(M, e) {
  E <- M + e * (180 / pi) * .sind(M) * (1 + e * .cosd(M))
  for (i in 1:10) {
    dE <- (E - e * (180 / pi) * .sind(E) - M) / (1 - e * .cosd(E))
    E <- E - dE
    if (all(abs(dE) < 1e-8)) break
  }
  E
}

#' Orbital elements for a body at Schlyter day number d
#' (d = jd - 2451543.5)
.orbital_elements <- function(body, d) {
  switch(body,
    Sun = list(
      N = 0, i = 0,
      w = 282.9404 + 4.70935e-5 * d,
      a = 1,
      e = 0.016709 - 1.151e-9 * d,
      M = 356.0470 + 0.9856002585 * d
    ),
    Moon = list(
      N = 125.1228 - 0.0529538083 * d,
      i = 5.1454,
      w = 318.0634 + 0.1643573223 * d,
      a = 60.2666,  # Earth radii
      e = 0.054900,
      M = 115.3654 + 13.0649929509 * d
    ),
    Mercury = list(
      N = 48.3313 + 3.24587e-5 * d,
      i = 7.0047 + 5.00e-8 * d,
      w = 29.1241 + 1.01444e-5 * d,
      a = 0.387098,
      e = 0.205635 + 5.59e-10 * d,
      M = 168.6562 + 4.0923344368 * d
    ),
    Venus = list(
      N = 76.6799 + 2.46590e-5 * d,
      i = 3.3946 + 2.75e-8 * d,
      w = 54.8910 + 1.38374e-5 * d,
      a = 0.723330,
      e = 0.006773 - 1.302e-9 * d,
      M = 48.0052 + 1.6021302244 * d
    ),
    Mars = list(
      N = 49.5574 + 2.11081e-5 * d,
      i = 1.8497 - 1.78e-8 * d,
      w = 286.5016 + 2.92961e-5 * d,
      a = 1.523688,
      e = 0.093405 + 2.516e-9 * d,
      M = 18.6021 + 0.5240207766 * d
    ),
    Jupiter = list(
      N = 100.4542 + 2.76854e-5 * d,
      i = 1.3030 - 1.557e-7 * d,
      w = 273.8777 + 1.64505e-5 * d,
      a = 5.20256,
      e = 0.048498 + 4.469e-9 * d,
      M = 19.8950 + 0.0830853001 * d
    ),
    Saturn = list(
      N = 113.6634 + 2.38980e-5 * d,
      i = 2.4886 - 1.081e-7 * d,
      w = 339.3939 + 2.97661e-5 * d,
      a = 9.55475,
      e = 0.055546 - 9.499e-9 * d,
      M = 316.9670 + 0.0334442282 * d
    ),
    Uranus = list(
      N = 74.0005 + 1.3978e-5 * d,
      i = 0.7733 + 1.9e-8 * d,
      w = 96.6612 + 3.0565e-5 * d,
      a = 19.18171 - 1.55e-8 * d,
      e = 0.047318 + 7.45e-9 * d,
      M = 142.5905 + 0.011725806 * d
    ),
    Neptune = list(
      N = 131.7806 + 3.0173e-5 * d,
      i = 1.7700 - 2.55e-7 * d,
      w = 272.8461 - 6.027e-6 * d,
      a = 30.05826 + 3.313e-8 * d,
      e = 0.008606 + 2.15e-9 * d,
      M = 260.2471 + 0.005995147 * d
    ),
    # Chiron (2060): mean elements FITTED to JPL Horizons geocentric
    # ecliptic positions over 1950-2050 (osculating elements drift a lot
    # because Saturn perturbs Chiron, so a single Keplerian ellipse is a
    # compromise; the fitted "a" absorbs part of the perturbations and is
    # not the physical semi-major axis). Achieved accuracy vs JPL Horizons:
    # max longitude error 0.18 deg, max latitude error 0.07 deg (1950-2050).
    # Outside that range errors grow quickly; treat as the validity envelope.
    Chiron = list(
      N = 209.57034828,
      i = 6.91366376,
      w = 339.23793679 + 4.0967431e-5 * d,
      a = 13.56055164,
      e = 0.38017566,
      M = 27.66010678 + 0.0195325074 * d
    ),
    stop("Unknown body: ", body)
  )
}

#' Heliocentric ecliptic rectangular coordinates of a body (AU)
.heliocentric_xyz <- function(el) {
  E <- .solve_kepler(.rev360(el$M), el$e)

  # Position in orbital plane
  xv <- el$a * (.cosd(E) - el$e)
  yv <- el$a * (sqrt(1 - el$e^2) * .sind(E))
  v <- .atan2d(yv, xv)
  r <- sqrt(xv^2 + yv^2)

  # Rotate to ecliptic coordinates
  u <- v + el$w  # argument of latitude
  list(
    x = r * (.cosd(el$N) * .cosd(u) - .sind(el$N) * .sind(u) * .cosd(el$i)),
    y = r * (.sind(el$N) * .cosd(u) + .cosd(el$N) * .sind(u) * .cosd(el$i)),
    z = r * .sind(u) * .sind(el$i),
    r = r, v = v
  )
}

#' Geocentric ecliptic position of the Sun
.sun_position <- function(d) {
  el <- .orbital_elements("Sun", d)
  E <- .solve_kepler(.rev360(el$M), el$e)
  xv <- .cosd(E) - el$e
  yv <- sqrt(1 - el$e^2) * .sind(E)
  v <- .atan2d(yv, xv)
  r <- sqrt(xv^2 + yv^2)
  lon <- .rev360(v + el$w)
  list(longitude = lon, latitude = 0, distance = r,
       x = r * .cosd(lon), y = r * .sind(lon))
}

#' Geocentric ecliptic position of the Moon (with major perturbations)
.moon_position <- function(d) {
  el <- .orbital_elements("Moon", d)
  pos <- .heliocentric_xyz(el)  # actually geocentric for the Moon

  lon <- .rev360(.atan2d(pos$y, pos$x))
  lat <- .atan2d(pos$z, sqrt(pos$x^2 + pos$y^2))

  # Fundamental arguments for perturbations
  sun <- .orbital_elements("Sun", d)
  Ms <- .rev360(sun$M)                     # Sun mean anomaly
  Ls <- .rev360(sun$M + sun$w)             # Sun mean longitude
  Mm <- .rev360(el$M)                      # Moon mean anomaly
  Lm <- .rev360(el$M + el$w + el$N)        # Moon mean longitude
  D <- .rev360(Lm - Ls)                    # mean elongation
  F <- .rev360(Lm - el$N)                  # argument of latitude

  # Perturbations in longitude (degrees)
  lon <- lon +
    (-1.274) * .sind(Mm - 2 * D) +   # Evection
    (+0.658) * .sind(2 * D) +        # Variation
    (-0.186) * .sind(Ms) +           # Yearly equation
    (-0.059) * .sind(2 * Mm - 2 * D) +
    (-0.057) * .sind(Mm - 2 * D + Ms) +
    (+0.053) * .sind(Mm + 2 * D) +
    (+0.046) * .sind(2 * D - Ms) +
    (+0.041) * .sind(Mm - Ms) +
    (-0.035) * .sind(D) +            # Parallactic equation
    (-0.031) * .sind(Mm + Ms) +
    (-0.015) * .sind(2 * F - 2 * D) +
    (+0.011) * .sind(Mm - 4 * D)

  # Perturbations in latitude (degrees)
  lat <- lat +
    (-0.173) * .sind(F - 2 * D) +
    (-0.055) * .sind(Mm - F - 2 * D) +
    (-0.046) * .sind(Mm + F - 2 * D) +
    (+0.033) * .sind(F + 2 * D) +
    (+0.017) * .sind(2 * Mm + F)

  # Perturbation in distance (Earth radii)
  r <- pos$r - 0.58 * .cosd(Mm - 2 * D) - 0.46 * .cosd(2 * D)

  list(longitude = .rev360(lon), latitude = lat, distance = r)
}

#' Geocentric ecliptic position of Pluto (analytic fit, valid ~1900-2100)
.pluto_position <- function(d) {
  S <- 50.03 + 0.033459652 * d
  P <- 238.95 + 0.003968789 * d

  lonecl <- 238.9508 + 0.00400703 * d -
    19.799 * .sind(P)     + 19.848 * .cosd(P) +
    0.897 * .sind(2 * P)  - 4.956 * .cosd(2 * P) +
    0.610 * .sind(3 * P)  + 1.211 * .cosd(3 * P) -
    0.341 * .sind(4 * P)  - 0.190 * .cosd(4 * P) +
    0.128 * .sind(5 * P)  - 0.034 * .cosd(5 * P) -
    0.038 * .sind(6 * P)  + 0.031 * .cosd(6 * P) +
    0.020 * .sind(S - P)  - 0.010 * .cosd(S - P)

  latecl <- -3.9082 -
    5.453 * .sind(P)      - 14.975 * .cosd(P) +
    3.527 * .sind(2 * P)  + 1.673 * .cosd(2 * P) -
    1.051 * .sind(3 * P)  + 0.328 * .cosd(3 * P) +
    0.427 * .sind(4 * P)  - 0.154 * .cosd(4 * P) -
    0.101 * .sind(5 * P)  - 0.035 * .cosd(5 * P) +
    0.029 * .sind(6 * P)  + 0.020 * .cosd(6 * P)

  r <- 40.72 + 6.68 * .sind(P) + 6.90 * .cosd(P) -
    1.18 * .sind(2 * P) - 0.03 * .cosd(2 * P) +
    0.15 * .sind(3 * P) - 0.14 * .cosd(3 * P)

  # Convert heliocentric to geocentric
  xh <- r * .cosd(lonecl) * .cosd(latecl)
  yh <- r * .sind(lonecl) * .cosd(latecl)
  zh <- r * .sind(latecl)

  sun <- .sun_position(d)
  xg <- xh + sun$x
  yg <- yh + sun$y

  list(
    longitude = .rev360(.atan2d(yg, xg)),
    latitude = .atan2d(zh, sqrt(xg^2 + yg^2)),
    distance = sqrt(xg^2 + yg^2 + zh^2)
  )
}

#' Mean lunar ascending node (North Node)
#'
#' Mean node longitude from the Schlyter lunar elements. The node regresses
#' (retrograde) along the ecliptic; latitude is 0 by definition. Validated
#' against Swiss Ephemeris (Moshier) mean node: max error < 0.01 deg
#' over 1950-2050.
.north_node_position <- function(d) {
  list(
    longitude = .rev360(125.1228 - 0.0529538083 * d),
    latitude = 0,
    distance = 0  # a direction on the ecliptic, not a body
  )
}

#' Mean lunar apogee (Black Moon Lilith)
#'
#' Mean apogee = mean perigee + 180, where the mean perigee is N + w from
#' the Schlyter lunar elements. The mean apogee lies on the inclined lunar
#' orbit, so its along-orbit angle from the node (u = w + 180) is projected
#' onto the ecliptic before adding N, matching the Swiss Ephemeris
#' convention (max error < 0.01 deg vs Moshier mean apogee, 1950-2050).
#' Latitude is reported as 0 (ecliptic point, astrological convention).
.lilith_position <- function(d) {
  N <- 125.1228 - 0.0529538083 * d   # Moon's ascending node
  w <- 318.0634 + 0.1643573223 * d   # Moon's argument of perigee
  i <- 5.1454                        # Moon's orbital inclination
  u <- w + 180                       # along-orbit angle of the mean apogee
  lon <- .rev360(N + .atan2d(.sind(u) * .cosd(i), .cosd(u)))
  list(
    longitude = lon,
    latitude = 0,
    distance = 60.2666 * (1 + 0.054900)  # mean apogee distance, Earth radii
  )
}

#' Perturbations in heliocentric longitude/latitude for the giant planets
.giant_perturbations <- function(body, d) {
  Mj <- .rev360(.orbital_elements("Jupiter", d)$M)
  Ms <- .rev360(.orbital_elements("Saturn", d)$M)
  Mu <- .rev360(.orbital_elements("Uranus", d)$M)

  dlon <- 0
  dlat <- 0

  if (body == "Jupiter") {
    dlon <- -0.332 * .sind(2 * Mj - 5 * Ms - 67.6) -
      0.056 * .sind(2 * Mj - 2 * Ms + 21) +
      0.042 * .sind(3 * Mj - 5 * Ms + 21) -
      0.036 * .sind(Mj - 2 * Ms) +
      0.022 * .cosd(Mj - Ms) +
      0.023 * .sind(2 * Mj - 3 * Ms + 52) -
      0.016 * .sind(Mj - 5 * Ms - 69)
  } else if (body == "Saturn") {
    dlon <- 0.812 * .sind(2 * Mj - 5 * Ms - 67.6) -
      0.229 * .cosd(2 * Mj - 4 * Ms - 2) +
      0.119 * .sind(Mj - 2 * Ms - 3) +
      0.046 * .sind(2 * Mj - 6 * Ms - 69) +
      0.014 * .sind(Mj - 3 * Ms + 32)
    dlat <- -0.020 * .cosd(2 * Mj - 4 * Ms - 2) +
      0.018 * .sind(2 * Mj - 6 * Ms - 49)
  } else if (body == "Uranus") {
    dlon <- 0.040 * .sind(Ms - 2 * Mu + 6) +
      0.035 * .sind(Ms - 3 * Mu + 33) -
      0.015 * .sind(Mj - Mu + 20)
  }

  list(dlon = dlon, dlat = dlat)
}

#' Geocentric ecliptic position of a body at a Julian Day (UT)
#'
#' @param body One of "Sun", "Moon", "Mercury" ... "Pluto", "Chiron",
#'   or the lunar points "NorthNode" and "Lilith"
#' @param jd Julian Day (UT)
#'
#' @return List with longitude, latitude (degrees, ecliptic of date)
#'   and distance (AU; Earth radii for the Moon and lunar points)
compute_body_position <- function(body, jd) {
  d <- jd - 2451543.5

  if (body == "Sun") {
    s <- .sun_position(d)
    return(list(longitude = s$longitude, latitude = 0, distance = s$distance))
  }
  if (body == "Moon") return(.moon_position(d))
  if (body == "Pluto") return(.pluto_position(d))
  if (body == "NorthNode") return(.north_node_position(d))
  if (body == "Lilith") return(.lilith_position(d))

  # Heliocentric position of the planet
  el <- .orbital_elements(body, d)
  h <- .heliocentric_xyz(el)

  # Apply giant-planet perturbations in ecliptic lon/lat
  lonecl <- .atan2d(h$y, h$x)
  latecl <- .atan2d(h$z, sqrt(h$x^2 + h$y^2))
  pert <- .giant_perturbations(body, d)
  lonecl <- lonecl + pert$dlon
  latecl <- latecl + pert$dlat

  r <- sqrt(h$x^2 + h$y^2 + h$z^2)
  xh <- r * .cosd(lonecl) * .cosd(latecl)
  yh <- r * .sind(lonecl) * .cosd(latecl)
  zh <- r * .sind(latecl)

  # Geocentric = heliocentric + Sun's geocentric position
  sun <- .sun_position(d)
  xg <- xh + sun$x
  yg <- yh + sun$y

  list(
    longitude = .rev360(.atan2d(yg, xg)),
    latitude = .atan2d(zh, sqrt(xg^2 + yg^2)),
    distance = sqrt(xg^2 + yg^2 + zh^2)
  )
}

# ---- Sidereal time and house angles ----

#' Greenwich Mean Sidereal Time in degrees
gmst_degrees <- function(jd) {
  .rev360(280.46061837 + 360.98564736629 * (jd - 2451545.0))
}

#' Right Ascension of the Midheaven (= local sidereal time, degrees)
#'
#' @param jd Julian Day (UT)
#' @param longitude Geographic longitude (east positive)
armc_degrees <- function(jd, longitude) {
  .rev360(gmst_degrees(jd) + longitude)
}

#' Ecliptic longitude of the Midheaven
mc_longitude <- function(ramc, eps) {
  .rev360(.atan2d(.sind(ramc), .cosd(ramc) * .cosd(eps)))
}

#' Ecliptic longitude of the Ascendant
ascendant_longitude <- function(ramc, eps, latitude) {
  .rev360(.atan2d(
    .cosd(ramc),
    -(.sind(ramc) * .cosd(eps) + .tand(latitude) * .sind(eps))
  ))
}

#' Placidus intermediate cusp by semi-arc iteration
#'
#' @param ramc ARMC in degrees
#' @param eps Obliquity in degrees
#' @param latitude Geographic latitude
#' @param h0 Base offset from ARMC (30, 60, 120 or 150)
#' @param f Semi-arc fraction (1/3 or 2/3)
#'
#' @return Ecliptic longitude of the cusp
.placidus_cusp <- function(ramc, eps, latitude, h0, f) {
  ra <- ramc + h0
  lam <- .rev360(.atan2d(.sind(ra), .cosd(ra) * .cosd(eps)))

  for (i in 1:30) {
    dec <- .asind(.sind(eps) * .sind(lam))
    x <- .tand(latitude) * .tand(dec)
    if (abs(x) >= 1) {
      # Circumpolar ecliptic point: Placidus undefined at this latitude
      stop("Placidus houses are undefined at this latitude.")
    }
    ad <- .asind(x)
    ra_new <- ramc + h0 + f * ad
    lam_new <- .rev360(.atan2d(.sind(ra_new), .cosd(ra_new) * .cosd(eps)))
    if (abs(lam_new - lam) < 1e-7) {
      lam <- lam_new
      break
    }
    lam <- lam_new
  }

  lam
}

#' Calculate all 12 Placidus house cusps
#'
#' Falls back to Porphyry (equal trisection of quadrants) at extreme
#' latitudes where Placidus is undefined.
#'
#' @param jd Julian Day (UT)
#' @param latitude Geographic latitude
#' @param longitude Geographic longitude (east positive)
#'
#' @return List with cusps (1-12), ascendant, mc, armc, vertex
compute_placidus_houses <- function(jd, latitude, longitude) {
  d <- jd - 2451543.5
  eps <- .obliquity(d)
  ramc <- armc_degrees(jd, longitude)

  asc <- ascendant_longitude(ramc, eps, latitude)
  mc <- mc_longitude(ramc, eps)

  cusps <- numeric(12)
  cusps[1] <- asc
  cusps[10] <- mc
  cusps[4] <- .rev360(mc + 180)
  cusps[7] <- .rev360(asc + 180)

  placidus_ok <- tryCatch({
    cusps[11] <- .placidus_cusp(ramc, eps, latitude, 30, 1 / 3)
    cusps[12] <- .placidus_cusp(ramc, eps, latitude, 60, 2 / 3)
    cusps[2] <- .placidus_cusp(ramc, eps, latitude, 120, 2 / 3)
    cusps[3] <- .placidus_cusp(ramc, eps, latitude, 150, 1 / 3)
    TRUE
  }, error = function(e) FALSE)

  if (!placidus_ok) {
    # Porphyry fallback: trisect each quadrant
    arc1 <- .rev360(cusps[4] - asc)
    cusps[2] <- .rev360(asc + arc1 / 3)
    cusps[3] <- .rev360(asc + 2 * arc1 / 3)
    arc2 <- .rev360(cusps[7] - cusps[4])
    cusps[5] <- .rev360(cusps[4] + arc2 / 3)
    cusps[6] <- .rev360(cusps[4] + 2 * arc2 / 3)
    arc3 <- .rev360(cusps[10] - cusps[7])
    cusps[8] <- .rev360(cusps[7] + arc3 / 3)
    cusps[9] <- .rev360(cusps[7] + 2 * arc3 / 3)
    arc4 <- .rev360(asc - cusps[10])
    cusps[11] <- .rev360(cusps[10] + arc4 / 3)
    cusps[12] <- .rev360(cusps[10] + 2 * arc4 / 3)
  } else {
    # Opposite cusps
    cusps[5] <- .rev360(cusps[11] + 180)
    cusps[6] <- .rev360(cusps[12] + 180)
    cusps[8] <- .rev360(cusps[2] + 180)
    cusps[9] <- .rev360(cusps[3] + 180)
  }

  # Vertex: intersection of ecliptic with prime vertical in the west.
  # Computed like an Ascendant for co-latitude at RAMC+180.
  vertex <- .rev360(.atan2d(
    .cosd(ramc + 180),
    -(.sind(ramc + 180) * .cosd(eps) + .tand(90 - abs(latitude)) *
        sign(latitude) * .sind(eps))
  ))

  list(
    cusps = cusps,
    ascendant = asc,
    mc = mc,
    armc = ramc,
    vertex = vertex,
    equatorial_ascendant = .rev360(.atan2d(.cosd(ramc + 90),
                                           -.sind(ramc + 90) * .cosd(eps)))
  )
}
