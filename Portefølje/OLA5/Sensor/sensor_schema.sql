-- ============================================================
-- Database "sensor" til persontælleren (OLA5 opgave 1)
-- Kør på serveren (Mac Terminal, SSH'et ind):  sudo mysql < sensor_schema.sql
-- ============================================================

CREATE DATABASE IF NOT EXISTS sensor;
USE sensor;

-- Rå afstandsmålinger. Samme design som forslaget i opgaven.
CREATE TABLE IF NOT EXISTS measurements (
  id          BIGINT AUTO_INCREMENT PRIMARY KEY,
  timestamp   DATETIME(3) DEFAULT CURRENT_TIMESTAMP(3),  -- hvornår serveren fik den
  location    VARCHAR(255),
  distance_cm DOUBLE,                                     -- NULL = intet ekko
  measured_at BIGINT,                                     -- ms siden 1970, fra ESP'ens ur
  INDEX idx_meas_time (measured_at)
);

-- Én række pr. passage: det algoritmen besluttede.
CREATE TABLE IF NOT EXISTS passages (
  id          BIGINT AUTO_INCREMENT PRIMARY KEY,
  timestamp   DATETIME(3) DEFAULT CURRENT_TIMESTAMP(3),
  location    VARCHAR(255),
  measured_at BIGINT,     -- passagens start, ms siden 1970
  duration_ms INT,        -- hvor længe noget var i strålen
  min_cm      DOUBLE,     -- nærmeste afstand
  slope_cm_s  DOUBLE,     -- hældning: minus = på vej mod sensoren
  direction   TINYINT,    -- 1 = IND / fra højre, -1 = UD / fra venstre, 0 = ukendt
  person      TINYINT,    -- 1 = person, 0 = ikke en person
  forced      TINYINT,    -- 1 = stoppet af 4-sekundersgrænsen
  concl_ms    INT,        -- tid fra start til dom
  std_cm      DOUBLE,     -- hvor meget afstanden svingede
  n_reads     INT,        -- antal målinger i passagen (READS er et reserveret ord i MySQL)
  grp         TINYINT,    -- 1 = sandsynligvis 2 personer (GROUP er et reserveret ord i SQL)
  INDEX idx_pas_time (measured_at)
);

-- Egen bruger til API'et. Må kun læse og skrive i sensor, ikke slette.
-- SKIFT koden, og skriv den samme i sensor.env
CREATE USER IF NOT EXISTS 'sensorapi'@'localhost' IDENTIFIED BY 'SKIFT_DENNE_KODE';
GRANT SELECT, INSERT ON sensor.* TO 'sensorapi'@'localhost';
FLUSH PRIVILEGES;
