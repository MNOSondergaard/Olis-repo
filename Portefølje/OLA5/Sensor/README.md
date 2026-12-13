# OLA5 opgave 1 – persontæller med HC-SR04, plumber-API og MySQL

Kæden er:

```
ESP8266 + HC-SR04  --POST /upload (JSON)-->  api.R (plumber)  --gemmer-->  MySQL (database sensor)
RStudio            --GET /passages-------->  api.R            --henter-->  MySQL  --JSON-->  R
```

API'et kører på min Ubuntu-server på AWS (EC2) som en systemd-service på port 8000. Testdataene er fra vores test på EK Lyngby den 2. december og er importeret fra `measurements.csv` og `passages.csv`.

## Filerne

| Fil | Hvad den gør | Hvor den kører |
|---|---|---|
| `arduino_simpel.ino` | Simpel persontæller til ESP8266 + HC-SR04. Måler 10 gange i sekundet og sender hvert 10. sekund til `/upload`. | ESP8266 |
| `api.R` | Plumber-API'et: `/status`, `/upload`, `/passages`, `/measurements`. Tjekker API-nøglen. | serveren |
| `sensor_schema.sql` | Opretter databasen `sensor`, tabellerne `measurements` og `passages` og brugeren `sensorapi` (kun SELECT og INSERT). | serveren |
| `sensor-api.service` | systemd-service, der holder API'et kørende, også efter genstart. | serveren |
| `sensor.env` | Skabelon til API-nøgle og database-login. Kun pladsholdere her. Den rigtige ligger som `~/sensor.env` på serveren. | serveren |
| `importer_sensordata.R` | Lægger testdataene fra CSV-filerne ind i databasen. Køres én gang. | serveren |
| `measurements.csv`, `passages.csv` | Rå målinger (14.009 rækker) og passager (135 rækker) fra 2. december. | – |
| `hent_data.R` | Henter data fra API'et ind i RStudio og laver det første plot. | min computer |

Den store sensorkode, som blev brugt til selve testen (med retning, dashboard og Discord), ligger i `../Arduino/arduinocode/arduinocode.ino`.

## Opsætning på serveren

```bash
sudo mysql < ~/sensor/sensor_schema.sql
sudo mysql -e "ALTER USER 'sensorapi'@'localhost' IDENTIFIED BY '<database-kode>';"
cp ~/sensor/sensor.env ~/sensor.env && chmod 600 ~/sensor.env && nano ~/sensor.env
cd ~/sensor && Rscript importer_sensordata.R
sudo cp ~/sensor/sensor-api.service /etc/systemd/system/
sudo systemctl daemon-reload && sudo systemctl enable --now sensor-api
curl http://localhost:8000/status
```

Port 8000 er åbnet i security group'en på AWS (Custom TCP, 8000). Alle andre porte er kun åbne for mine egne IP-adresser.

## Hent data i RStudio

`hent_data.R` læser server og nøgle fra `.Renviron` på min computer, så nøglen ikke står i koden:

```
SENSOR_SERVER=http://<server-ip>:8000
SENSOR_API_KEY=<api-nøgle>
```

`timer=1000` i URL'en betyder de seneste 1.000 timer. Testen den 2. december skal ligge inden for det tidsrum, ellers skal tallet sættes op.

## Algoritmen i den simple sensorkode

1. Ved opstart måler sensoren afstanden til den tomme døråbning (gennemsnit af 20 målinger).
2. Er afstanden mindst 30 cm kortere end den tomme dør, står der nogen i strålen.
3. En passage på mindst 150 ms tæller som en person. Kortere er støj.
4. Den simple kode regner ikke retning (ind/ud) ud. De felter sendes som 0.

Ledninger: VCC til 5V (VU), GND til G, TRIG til D5 og ECHO til D6, med en spændingsdeler (fx 1k og 2k) før D6.
