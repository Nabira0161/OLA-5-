-- =====================================================================
-- OLA5 Opgave 2: SELECT's til dokumentationen (efter mindst 2 kørsler)
-- =====================================================================
USE bilbasen_ola5opg2;

-- 1) Alle kørsler med tidspunkt – viser mindst 2 kørsler på forskellige dage
SELECT * FROM koersel ORDER BY tidspunkt;

-- 2) Antal biler og solgte pr. model pr. dag
SELECT b.model, o.scrapedate,
       SUM(o.sold = FALSE) AS til_salg,
       SUM(o.sold = TRUE)  AS solgt,
       MIN(o.scrapetime)   AS timestamp
FROM observation o
JOIN bil b ON b.carid = o.carid
GROUP BY b.model, o.scrapedate
ORDER BY o.scrapedate, b.model;

-- 3) Samme biler set i begge kørsler (carid, km, pris, timestamp)
SELECT carid, scrapetime, km, price, sold
FROM observation
WHERE carid IN (SELECT carid FROM observation GROUP BY carid HAVING COUNT(*) >= 2)
ORDER BY carid, scrapetime
LIMIT 20;

-- 4) Solgte biler med dato
SELECT o.carid, b.model, o.scrapedate AS solgt_dato, b.link
FROM observation o
JOIN bil b ON b.carid = o.carid
WHERE o.sold = TRUE;

-- 5) Biler hvor prisen har ændret sig mellem to kørsler
SELECT ny.carid, b.model,
       gammel.scrapedate AS dato_foer,  gammel.price AS pris_foer,
       ny.scrapedate     AS dato_efter, ny.price     AS pris_efter,
       ny.price - gammel.price AS aendring
FROM observation ny
JOIN observation gammel
  ON gammel.carid = ny.carid
 AND gammel.scrapedate = (SELECT MAX(o.scrapedate) FROM observation o
                          WHERE o.carid = ny.carid AND o.scrapedate < ny.scrapedate)
JOIN bil b ON b.carid = ny.carid
WHERE ny.sold = FALSE AND gammel.sold = FALSE
  AND ny.price <> gammel.price
ORDER BY ny.scrapedate, ny.carid;

-- 6) Tre tilfældige biler med link – åbn dem i browseren som bevis
SELECT o.carid, b.model, b.aargang, o.km, o.price, o.scrapetime, b.link
FROM observation o
JOIN bil b ON b.carid = o.carid
WHERE o.sold = FALSE
ORDER BY RAND()
LIMIT 3;

-- 7) Kontrol af fejlhåndteringen: dage hvor ikke begge modeller blev gemt præcis en gang
--    Ingen rækker = begge modeller er gemt en gang hver dag.
--    En række = en model mangler (fejl fanget af tryCatch) eller er kørt to gange.
--    Slå datoen op i scrape_log.txt for at se fejlbeskeden.
SELECT DATE(tidspunkt) AS dato, COUNT(*) AS antal_koersler
FROM koersel
GROUP BY DATE(tidspunkt)
HAVING COUNT(*) <> 2;