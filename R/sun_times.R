# Times of sunrise, sunset and twilight, which create_depth_stats() uses for
# day and night from a GPS track.
#
# The calculations follow SunCalc by Vladimir Agafonkin
# (https://github.com/mourner/suncalc), from the formulas at
# https://aa.quae.nl/en/reken/zonpositie.html, under this licence:
#
#   Copyright (c) 2014, Vladimir Agafonkin
#   All rights reserved.
#
#   Redistribution and use in source and binary forms, with or without
#   modification, are permitted provided that the following conditions are
#   met:
#
#   1. Redistributions of source code must retain the above copyright notice,
#      this list of conditions and the following disclaimer.
#   2. Redistributions in binary form must reproduce the above copyright
#      notice, this list of conditions and the following disclaimer in the
#      documentation and/or other materials provided with the distribution.
#
#   THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS
#   IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
#   THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
#   PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR
#   CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
#   EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
#   PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
#   PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
#   LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
#   NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
#   SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

# Height of the sun's centre at each event, in degrees: the morning and
# evening events of each type
sun_events <- list(
  sunrise = list(angle = -0.833, rising = TRUE),
  sunset = list(angle = -0.833, rising = FALSE),
  dawn = list(angle = -6, rising = TRUE),
  dusk = list(angle = -6, rising = FALSE),
  nauticalDawn = list(angle = -12, rising = TRUE),
  nauticalDusk = list(angle = -12, rising = FALSE),
  nightEnd = list(angle = -18, rising = TRUE),
  night = list(angle = -18, rising = FALSE)
)

# Times (POSIXct, to the second) of the chosen events on each Julian day
# around the given times (POSIXct seconds), at each position. NA where the sun
# doesn't reach the event's height.
sun_event_times <- function(time, lat, lon, events) {
  rad <- pi / 180
  day_s <- 60 * 60 * 24
  J1970 <- 2440588
  J2000 <- 2451545
  J0 <- 9e-04
  obliquity <- rad * 23.4397

  lw <- rad * -lon
  phi <- rad * lat
  d <- (time / day_s - 0.5 + J1970) - J2000
  n <- round(d - J0 - lw / (2 * pi))
  ds <- J0 + (0 + lw) / (2 * pi) + n
  M <- rad * (357.5291 + 0.98560028 * ds)
  C <- rad * (1.9148 * sin(M) + 0.02 * sin(2 * M) + 3e-04 * sin(3 * M))
  L <- M + C + rad * 102.9372 + pi
  dec <- asin(sin(0) * cos(obliquity) + cos(0) * sin(obliquity) * sin(L))
  transit <- function(ds) J2000 + ds + 0.0053 * sin(M) - 0.0069 * sin(2 * L)
  Jnoon <- transit(ds)

  from_julian <- function(j) floor((j + 0.5 - J1970) * day_s)
  lapply(stats::setNames(events, events), function(event) {
    h <- sun_events[[event]]$angle * rad
    w <- suppressWarnings(acos((sin(h) - sin(phi) * sin(dec)) / (cos(phi) * cos(dec))))
    Jset <- transit(J0 + (w + lw) / (2 * pi) + n)
    from_julian(if (sun_events[[event]]$rising) Jnoon - (Jset - Jnoon) else Jset)
  })
}

# Times of sunrise, sunset or twilight on each local date at each position:
# a data frame of date, lat, lon and a POSIXct column (in time zone tz) for
# each event. An event that doesn't happen within the local day (from local
# midnight to the next) is NA, e.g. where the sun doesn't set.
#
# Each date's times are first worked out from noon UTC on that date. As the
# local day can start or end on another UTC date, where an event falls
# outside the local day it is taken from the next or previous date instead, or
# those two days either side.
#' @noRd
sunlight_times <- function(date, lat, lon, tz = "UTC", events = c("sunrise", "sunset")) {
  stopifnot(inherits(date, "Date"), all(events %in% names(sun_events)))
  n <- max(length(date), length(lat), length(lon))
  date <- rep_len(date, n)
  lat <- rep_len(lat, n)
  lon <- rep_len(lon, n)
  midnight <- function(d) {
    as.numeric(lubridate::force_tz(as.POSIXct(as.numeric(d) * 86400, tz = "UTC"), tz, roll_dst = "boundary"))
  }
  day_start <- midnight(date)
  day_end <- midnight(date + 1)
  noon <- function(d) as.numeric(d) * 86400 + 12 * 3600

  times <- lapply(stats::setNames(events, events), function(e) rep(NA_real_, n))
  rows <- seq_len(n)
  # From noon UTC on the date, then the dates either side, for the rows still
  # without a time within the local day
  for (shift in c(0, 1, -1, 2, -2)) {
    if (length(rows) == 0) break
    cand <- sun_event_times(noon(date[rows] + shift), lat[rows], lon[rows], events)
    for (event in events) {
      x <- cand[[event]]
      found <- is.na(times[[event]][rows]) & !is.na(x) & x >= day_start[rows] & x < day_end[rows]
      times[[event]][rows[found]] <- x[found]
    }
    rows <- rows[Reduce(`|`, lapply(times, function(t) is.na(t[rows])))]
  }
  out <- data.frame(date = date, lat = lat, lon = lon)
  for (event in events) out[[event]] <- as.POSIXct(times[[event]], origin = "1970-01-01", tz = tz)
  out
}

# Solar noon (seconds since 1970, UTC), when the sun is highest, on each date
# at each longitude: the sun's transit nearest local mean noon. Used for days
# in local solar time (see day_start_times()).
#' @noRd
solar_noon <- function(date, lon) {
  rad <- pi / 180
  day_s <- 60 * 60 * 24
  J1970 <- 2440588
  J2000 <- 2451545
  J0 <- 9e-04
  time <- as.numeric(date) * day_s + 12 * 3600 - lon / 15 * 3600
  lw <- rad * -lon
  d <- (time / day_s - 0.5 + J1970) - J2000
  n <- round(d - J0 - lw / (2 * pi))
  ds <- J0 + (0 + lw) / (2 * pi) + n
  M <- rad * (357.5291 + 0.98560028 * ds)
  C <- rad * (1.9148 * sin(M) + 0.02 * sin(2 * M) + 3e-04 * sin(3 * M))
  L <- M + C + rad * 102.9372 + pi
  Jnoon <- J2000 + ds + 0.0053 * sin(M) - 0.0069 * sin(2 * L)
  (Jnoon + 0.5 - J1970) * day_s
}

# Whether the sun stays above (1) or below (-1) the height of an event all
# day, or crosses it (0), on each date at each position: where an event
# doesn't happen, whether that is polar day or polar night
#' @noRd
sun_side <- function(date, lat, lon, event) {
  rad <- pi / 180
  day_s <- 60 * 60 * 24
  J1970 <- 2440588
  J2000 <- 2451545
  obliquity <- rad * 23.4397
  # The sun's declination at solar noon on the date
  d <- (solar_noon(date, lon) / day_s - 0.5 + J1970) - J2000
  M <- rad * (357.5291 + 0.98560028 * d)
  C <- rad * (1.9148 * sin(M) + 0.02 * sin(2 * M) + 3e-04 * sin(3 * M))
  L <- M + C + rad * 102.9372 + pi
  dec <- asin(sin(obliquity) * sin(L))
  h <- sun_events[[event]]$angle * rad
  phi <- rad * lat
  x <- (sin(h) - sin(phi) * sin(dec)) / (cos(phi) * cos(dec))
  ifelse(x < -1, 1L, ifelse(x > 1, -1L, 0L))
}
