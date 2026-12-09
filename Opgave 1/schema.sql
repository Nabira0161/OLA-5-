-- Database og tabel til sensormålinger (opgave 1, OLA 5)
CREATE DATABASE IF NOT EXISTS iot;
USE iot;

CREATE TABLE IF NOT EXISTS measurements (
  id BIGINT AUTO_INCREMENT PRIMARY KEY,
  timestamp DATETIME(3) DEFAULT CURRENT_TIMESTAMP(3),  -- hvornår rækken blev gemt
  location VARCHAR(255),                                -- sensor-ID
  distance_cm DOUBLE,                                   -- afstand i cm (-1 = ingen måling)
  measured_at BIGINT                                    -- hvornår målingen blev taget (Unix-tid i ms)
);
