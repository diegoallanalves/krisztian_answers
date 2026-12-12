FICTIONAL PRACTICE DATA ONLY — NOT OFFICIAL LONDON OR POLICE DATA

Unzip this archive into the root of your existing RStudio project so that
the data/ folder sits beside the R or Rmd file.

asb.csv: 1571 rows, of which 1568 valid mapped fictional ASB records;
two ASB rows have unusable coordinates (one blank, one 0,0), and one
row is another crime type. Months span January–December 2025.
msoa.geojson: 36 fictional grid polygons in WGS84 longitude/latitude.
london.geojson: one fictional rectangular study boundary containing them.
population.csv: 36 imaginary population counts joined via msoa21cd.
deprivation.csv: 36 imaginary household deprivation percentages, 0–100,
joined via msoa21cd. This is not a real Census extract.

Expected after cleaning: 1568 ASB points; 36 areas; one area with zero
incidents; no missing population or deprivation joins. The values were
designed for practising mapping, point-in-polygon, rates, regression and
spatial patterns. They must never be used as evidence for actual London.

In RStudio run getwd() and list.files("data") to check the project location.
