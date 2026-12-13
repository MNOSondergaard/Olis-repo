// OLA5 opgave 1 - simpel persontæller med HC-SR04 og ESP8266
// Sensoren måler afstanden 10 gange i sekundet. Når afstanden falder et godt stykke
// under den tomme døråbning, står der nogen i strålen = en passage.
// Hvert 10. sekund sendes målinger og passager som JSON til plumber-API'et,
// som gemmer dem i MySQL (tabellerne measurements og passages).
//
// Ledninger: VCC -> 5V (VU), GND -> G, TRIG -> D5, ECHO -> D6
// ECHO giver 5V, så brug en spændingsdeler (fx 1k + 2k) ned til 3,3V på D6.

#include <ESP8266WiFi.h>
#include <ESP8266HTTPClient.h>

// ---- Ret de her til jeres eget setup ----
const char* WIFI_NAME     = "DIT_WIFI_NAVN";
const char* WIFI_PASSWORD = "DIT_WIFI_PASSWORD";
const char* SERVER_URL    = "http://DIN_SERVER_IP:8000";   // jeres plumber-API
const char* API_KEY       = "DIN_API_NOEGLE";              // samme som SENSOR_API_KEY på serveren
const char* LOCATION      = "EK Lyngby";                   // gemmes i kolonnen location

const uint8_t TRIG_PIN = D5;
const uint8_t ECHO_PIN = D6;
const unsigned long SAMPLE_MS = 100;       // én måling pr. 100 ms
const unsigned long UPLOAD_MS = 10000;     // send hvert 10. sekund
const float MAX_CM = 200.0;                // længere væk = intet ekko
const float TRIGGER_CM = 30.0;             // så meget kortere end tom dør = nogen i strålen
const unsigned long MIN_PERSON_MS = 150;   // kortere passager er støj, ikke en person

float baseline = MAX_CM;        // afstanden til den tomme døråbning
long long clockOffset = 0;      // serverens ur minus ESP'ens millis()

// passage i gang
bool inBeam = false;
unsigned long beamStart = 0;
float beamMin = MAX_CM;
int beamReads = 0;

// det der venter på at blive sendt
String rows = "";
String passages = "";
unsigned long lastSample = 0, lastUpload = 0;

// Én måling i cm. -1 betyder intet ekko
float readDistance() {
  digitalWrite(TRIG_PIN, LOW);  delayMicroseconds(2);
  digitalWrite(TRIG_PIN, HIGH); delayMicroseconds(10);
  digitalWrite(TRIG_PIN, LOW);
  unsigned long us = pulseIn(ECHO_PIN, HIGH, 12000);   // ca. 2 m
  if (us == 0) return -1;
  float cm = us / 58.0;
  return cm > MAX_CM ? -1 : cm;
}

// Klokken i ms siden 1970, så R kan lave den om til dansk tid
long long nowMs() { return clockOffset + (long long)millis(); }

// long long som tekst. Deles i sekunder og ms, fordi printf på ESP8266 ikke altid kan %lld
String msStr(long long ms) {
  char buf[24];
  snprintf(buf, sizeof(buf), "%lu%03lu", (unsigned long)(ms / 1000), (unsigned long)(ms % 1000));
  return String(buf);
}

// Spørger serveren om klokken (GET /status svarer med server_ms)
void syncClock() {
  WiFiClient client; HTTPClient http;
  if (!http.begin(client, String(SERVER_URL) + "/status")) return;
  if (http.GET() == 200) {
    String s = http.getString();
    int i = s.indexOf("server_ms") + 11;
    clockOffset = atoll(s.substring(i).c_str()) - (long long)millis();
  }
  http.end();
}

// Sender alt der venter. Body har samme form som den store kode, så api.R virker uændret
void upload() {
  if (clockOffset == 0) syncClock();        // uret blev ikke stillet ved opstart
  if (rows == "" && passages == "") return;
  String j = "{\"location\":\"" + String(LOCATION) + "\",\"rows\":[" + rows + "],\"passages\":[" + passages + "]}";
  WiFiClient client; HTTPClient http;
  if (!http.begin(client, String(SERVER_URL) + "/upload")) return;
  http.addHeader("Content-Type", "application/json");
  http.addHeader("X-API-Key", API_KEY);
  int code = http.POST(j);
  http.end();
  Serial.printf("Upload: %d\n", code);
  if (code == 200) { rows = ""; passages = ""; }   // ellers prøver vi igen næste gang
}

void setup() {
  Serial.begin(115200);
  pinMode(TRIG_PIN, OUTPUT);
  pinMode(ECHO_PIN, INPUT);

  WiFi.begin(WIFI_NAME, WIFI_PASSWORD);
  while (WiFi.status() != WL_CONNECTED) { delay(300); Serial.print("."); }
  Serial.println("\nWiFi ok");
  syncClock();

  // Lær den tomme døråbning: gennemsnit af 20 målinger. Stå ude af strålen imens
  float sum = 0; int n = 0;
  for (int i = 0; i < 20; i++) {
    float d = readDistance();
    if (d > 0) { sum += d; n++; }
    delay(SAMPLE_MS);
  }
  if (n > 0) baseline = sum / n;
  Serial.printf("Tom dør: %.1f cm\n", baseline);
}

void loop() {
  unsigned long now = millis();

  if (now - lastSample >= SAMPLE_MS) {
    lastSample = now;
    float d = readDistance();
    bool someone = d > 0 && d < baseline - TRIGGER_CM;

    // gem målingen, kun når der er ekko
    if (d > 0) {
      if (rows != "") rows += ",";
      rows += "[" + msStr(nowMs()) + "," + String(d, 1) + "]";
    }

    if (someone && !inBeam) {            // en passage starter
      inBeam = true; beamStart = now; beamMin = d; beamReads = 0;
    }
    if (someone) {                       // passagen er i gang
      beamReads++;
      if (d < beamMin) beamMin = d;
    }
    if (!someone && inBeam) {            // passagen er slut
      inBeam = false;
      unsigned long dur = now - beamStart;
      int person = dur >= MIN_PERSON_MS ? 1 : 0;
      // 11 felter i samme rækkefølge som api.R: ms, varighed, min_cm, slope, retning,
      // person, forced, concl_ms, std_cm, n_reads, grp. Felter den simple kode ikke regner = 0
      if (passages != "") passages += ",";
      passages += "[" + msStr(nowMs() - dur) + "," + String(dur) + "," + String(beamMin, 1) +
                  ",0,0," + String(person) + ",0,0,0," + String(beamReads) + ",0]";
      Serial.printf("Passage: %lu ms, min %.1f cm, person=%d\n", dur, beamMin, person);
    }
  }

  if (now - lastUpload >= UPLOAD_MS) {
    lastUpload = now;
    if (WiFi.status() == WL_CONNECTED) upload();
  }
}
