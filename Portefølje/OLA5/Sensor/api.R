# api.R - sensor 
# Plumber-API på Ubuntu-serveren.
#   ESP'en  --POST /upload (JSON)-->  api.R  --gemmer-->  MySQL
#   R       --GET /passages-------->  api.R  --henter-->  MySQL  --JSON-->  R
#
# Plumber læser #*-kommentarerne og kobler hver funktion til en adresse.
# Servicen starter det hele med: plumber::pr_run(plumber::pr("api.R"), port = 8000)
# Se loggen live på serveren: journalctl -u sensor-api -f

library(plumber)
library(DBI)
library(RMariaDB)
library(jsonlite)


# ---- Hjælpefunktioner ---------------------------------------

# Skriv en linje i loggen med tidspunkt
log_msg <- function(...) {
  message(format(Sys.time(), "%H:%M:%S"), " | ", ...)
}

# Forbind til MySQL. Brugernavn og kode ligger i ~/sensor.env, ikke i koden.
forbind <- function() {
  dbConnect(MariaDB(),
            dbname   = "sensor",
            host     = "localhost",
            user     = Sys.getenv("SENSOR_DB_USER"),
            password = Sys.getenv("SENSOR_DB_PASS"),
            bigint   = "numeric")
}

# Passer nøglen? ESP'en sender den i headeren X-API-Key, R sender den som ?key=
key_ok <- function(req) {
  sendt <- req$HTTP_X_API_KEY
  if (is.null(sendt)) sendt <- req$argsQuery$key
  !is.null(sendt) && identical(sendt, Sys.getenv("SENSOR_API_KEY"))
}

# Klokken nu i millisekunder siden 1970 (samme format som ESP'en bruger)
nu_ms <- function() round(as.numeric(Sys.time()) * 1000)


# ---- 1. Status -------------------------------------------------

#* Lever API'et? Svarer også med serverens ur, så ESP'en kan stille sit ur.
#* @get /status
#* @serializer unboxedJSON list(digits = NA)
function() {
  list(ok = TRUE, server_ms = nu_ms())
}


# ---- 2. Upload: ESP'en sender data hertil -----------------------

#* ESP'en sender målinger og passager som JSON.
#* Body: {"location": "...", "rows": [[ms, cm], ...],
#*        "passages": [[ms, dur, min_cm, slope, dir, person, forced, concl, std, reads, grp], ...]}
#* @post /upload
#* @serializer unboxedJSON list(digits = NA)
function(req, res) {

  # Trin 1: tjek nøglen
  if (!key_ok(req)) {
    log_msg("Upload afvist: forkert nøgle")
    res$status <- 401
    return(list(ok = FALSE, fejl = "forkert eller manglende nøgle"))
  }

  # Trin 2: åbn JSON-kuverten
  log_msg("Rå data fra ESP: ", substr(req$postBody, 1, 400))
  data <- fromJSON(req$postBody)
  sted <- data$location

  con <- forbind()
  on.exit(dbDisconnect(con))

  # Trin 3: gem målingerne (2 kolonner: tid og afstand)
  n_maal <- 0
  if (length(data$rows) > 0) {
    m <- matrix(data$rows, ncol = 2)
    maalinger <- data.frame(location    = sted,
                            measured_at = m[, 1],
                            distance_cm = m[, 2])
    dbAppendTable(con, "measurements", maalinger)
    n_maal <- nrow(maalinger)
  }

  # Trin 4: gem passagerne (11 kolonner i fast rækkefølge)
  n_pas <- 0
  if (length(data$passages) > 0) {
    p <- matrix(data$passages, ncol = 11)
    passager <- data.frame(location    = sted,
                           measured_at = p[, 1],
                           duration_ms = p[, 2],
                           min_cm      = p[, 3],
                           slope_cm_s  = p[, 4],
                           direction   = p[, 5],
                           person      = p[, 6],
                           forced      = p[, 7],
                           concl_ms    = p[, 8],
                           std_cm      = p[, 9],
                           n_reads     = p[, 10],
                           grp         = p[, 11])
    dbAppendTable(con, "passages", passager)
    n_pas <- nrow(passager)
  }

  log_msg("Upload fra ", sted, ": ", n_maal, " målinger, ", n_pas, " passager gemt")
  list(ok = TRUE, rows = n_maal, passages = n_pas, server_ms = nu_ms())
}


# ---- 3. Hent: R spørger efter data -----------------------------

#* Hent passager fra de seneste timer, fx /passages?timer=6&key=...
#* @get /passages
#* @serializer json list(digits = NA)
function(req, res, timer = 24, ...) {
  if (!key_ok(req)) {
    res$status <- 401
    return(list(fejl = "forkert eller manglende nøgle"))
  }
  fra <- nu_ms() - as.numeric(timer) * 3600 * 1000
  con <- forbind()
  on.exit(dbDisconnect(con))
  svar <- dbGetQuery(con,
                     "SELECT * FROM passages WHERE measured_at >= ? ORDER BY measured_at",
                     params = list(fra))
  log_msg("Hentet ", nrow(svar), " passager (", timer, " timer)")
  svar
}

#* Hent rå målinger fra de seneste timer, fx /measurements?timer=1&key=...
#* @get /measurements
#* @serializer json list(digits = NA)
function(req, res, timer = 1, ...) {
  if (!key_ok(req)) {
    res$status <- 401
    return(list(fejl = "forkert eller manglende nøgle"))
  }
  fra <- nu_ms() - as.numeric(timer) * 3600 * 1000
  con <- forbind()
  on.exit(dbDisconnect(con))
  svar <- dbGetQuery(con,
                     "SELECT * FROM measurements WHERE measured_at >= ? ORDER BY measured_at",
                     params = list(fra))
  log_msg("Hentet ", nrow(svar), " målinger (", timer, " timer)")
  svar
}
