-- =====================================================================
-- OLA5 Opgave 2: Database til VW ID.5 og VW ID.7 fra Bilbasen
-- Fokus: carid, km og pris. Ingen forhandleroplysninger.
--
-- bil         = én række pr. bil (carid, model, årgang, link)
-- observation = én række pr. bil pr. kørsel (km, pris, dato)
--               + nye rækker med sold = TRUE og dato, når en bil forsvinder
-- koersel     = logning af hver kørsel
-- =====================================================================

CREATE DATABASE IF NOT EXISTS bilbasen_ola5_opgave2
  CHARACTER SET utf8mb4
  COLLATE utf8mb4_danish_ci;

USE bilbasen_ola5_opgave2;

-- bil: én række pr. bil
CREATE TABLE IF NOT EXISTS bil (
  carid   INT          NOT NULL,          -- Bilbasens id (tallet sidst i linket)
  model   VARCHAR(10)  NOT NULL,          -- 'ID.5' eller 'ID.7'
  aargang SMALLINT,                       -- fx 2022 (fra "10/2022")
  link    VARCHAR(255) NOT NULL,          -- link til annoncen (bevis)
  PRIMARY KEY (carid)
);

-- observation: hvad vi så hver dag
CREATE TABLE IF NOT EXISTS observation (
  carid      INT      NOT NULL,
  scrapedate DATE     NOT NULL,           -- dato for kørslen
  scrapetime DATETIME NOT NULL,           -- præcist tidspunkt (timestamp)
  km         INT,                         -- kilometertal (NULL i solgt-rækker)
  price      INT,                         -- pris (NULL i solgt-rækker)
  sold       BOOLEAN  NOT NULL DEFAULT FALSE,   -- TRUE = bilen er forsvundet = solgt
  PRIMARY KEY (carid, scrapedate),
  FOREIGN KEY (carid) REFERENCES bil(carid)
);

-- koersel: logning – én række pr. søgning pr. kørsel
CREATE TABLE IF NOT EXISTS koersel (
  koersel_id    INT AUTO_INCREMENT PRIMARY KEY,
  tidspunkt     DATETIME NOT NULL,        -- hvornår kørslen skete
  model         VARCHAR(10),              -- 'ID.5' eller 'ID.7'
  antal_biler   INT,                      -- biler til salg i dag
  antal_nye     INT,                      -- nye siden sidst      (anti_join)
  antal_aendret INT,                      -- ny pris              (inner_join)
  antal_solgt   INT                       -- forsvundet = solgt   (anti_join)
);