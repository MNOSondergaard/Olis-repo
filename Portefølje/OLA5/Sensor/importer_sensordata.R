# importer_sensordata.R - lægger Caspers sensordata ind i jeres egen sensor-database
# Kør én gang på serveren: cd ~/sensor && Rscript importer_sensordata.R

library(DBI)
library(RMariaDB)

# samme login som API'et bruger
readRenviron("~/sensor.env")
con <- dbConnect(MariaDB(), dbname = "sensor", host = "localhost",
                 user = Sys.getenv("SENSOR_DB_USER"),
                 password = Sys.getenv("SENSOR_DB_PASS"),
                 bigint = "numeric")

# tom celle i csv'en = NULL i databasen (fx intet ekko i distance_cm)
maalinger <- read.csv("measurements.csv", na.strings = "")
passager  <- read.csv("passages.csv", na.strings = "")

# stop hvis der allerede er data, så vi ikke får dubletter
if (dbGetQuery(con, "SELECT COUNT(*) AS n FROM passages")$n > 0) {
  stop("Der er allerede data i sensor-databasen. Import springes over.")
}

dbAppendTable(con, "measurements", maalinger)
dbAppendTable(con, "passages", passager)

print(dbGetQuery(con, "SELECT COUNT(*) AS maalinger FROM measurements"))
print(dbGetQuery(con, "SELECT COUNT(*) AS passager FROM passages"))
dbDisconnect(con)
