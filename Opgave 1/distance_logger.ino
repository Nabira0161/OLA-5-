#include <ESP8266WiFi.h>
#include <ESP8266WebServer.h>
#include <LittleFS.h>
#include <time.h>
#include <sys/time.h>

const char* WIFI_NAME = "DIT_WIFI_NAVN";
const char* WIFI_PASSWORD = "DIT_WIFI_PASSWORD";

// Denmark: automatically switches between winter and summer time.
const char* TIME_ZONE = "CET-1CEST,M3.5.0,M10.5.0/3";

const uint8_t TRIG_PIN = 14;  // D5
const uint8_t ECHO_PIN = 12;  // D6, through voltage divider

const char* CSV_PATH = "/distance.csv";

// Én måling hvert 0,2 sekund.
// Vi ændrede selv intervallet fra 500 ms til 200 ms før forsøgene 30/11/2026,
// så sensoren kunne nå at fange en person, der går hurtigt forbi.
const unsigned long SAMPLE_INTERVAL = 200;

// Approximately 2 hours and 5-10 minutes with millisecond timestamps.
// Recording stops at this limit; existing data is preserved.
const size_t MAX_CSV_BYTES = 450000;

ESP8266WebServer server(80);

bool recording = false;
unsigned long lastSample = 0;
String statusMessage = "Ready. Press Start to record.";

bool clockReady() {
  return time(nullptr) > 1700000000;
}

bool createCSV() {
  File file = LittleFS.open(CSV_PATH, "w");
  if (!file) return false;

  const char* header = "date,time,distance_cm\n";
  size_t written = file.print(header);

  file.close();
  return written == strlen(header);
}

void redirectHome() {
  server.sendHeader("Location", "/");
  server.send(303, "text/plain", "");
}

void showPage() {
  size_t fileSize = 0;

  File file = LittleFS.open(CSV_PATH, "r");
  if (file) {
    fileSize = file.size();
    file.close();
  }

  String html;
  html.reserve(2000);

  html += F(
    "<!doctype html><html><head>"
    "<meta name='viewport' content='width=device-width,initial-scale=1'>"
    "<title>Distance logger</title>"
    "<style>"
    "body{font-family:Arial;max-width:600px;margin:40px auto;padding:16px}"
    "button,a{display:inline-block;padding:12px;margin:6px 0}"
    "</style></head><body>"
    "<h1>Distance logger</h1>"
  );

  html += "<p><strong>Status:</strong> " + statusMessage + "</p>";

  html += String("<p>Recording: ") +
          (recording ? "Yes" : "No") +
          "</p>";

  html += String("<p>Clock: ") +
          (clockReady() ? "Synchronized" : "Waiting for internet time") +
          "</p>";

  html += "<p>CSV size: " + String(fileSize) + " bytes</p>";

  html += F(
    "<p>Interval: 0.2 seconds (200 ms).</p>"
    "<p>Time zone: Denmark. Timestamps include milliseconds.</p>"
    "<form method='POST' action='/start'>"
    "<button>Start / resume recording</button></form>"
    "<form method='POST' action='/stop'>"
    "<button>Stop recording</button></form>"
    "<p><a href='/download'>Download CSV</a></p>"
    "<form method='POST' action='/clear' "
    "onsubmit=\"return confirm('Delete all recorded measurements?')\">"
    "<button>Clear measurements</button></form>"
    "<p><a href='/'>Refresh status</a></p>"
    "</body></html>"
  );

  server.sendHeader("Cache-Control", "no-store");
  server.send(200, "text/html", html);
}

void sampleDistance() {
  // Capture date, time and milliseconds at measurement start.
  struct timeval now;
  gettimeofday(&now, nullptr);

  time_t seconds = now.tv_sec;
  struct tm localTime;
  localtime_r(&seconds, &localTime);

  char dateTime[24];
  strftime(
    dateTime,
    sizeof(dateTime),
    "%Y-%m-%d,%H:%M:%S",
    &localTime
  );

  char timestamp[32];
  snprintf(
    timestamp,
    sizeof(timestamp),
    "%s.%03ld",
    dateTime,
    (long)(now.tv_usec / 1000)
  );

  // Trigger the HC-SR04.
  digitalWrite(TRIG_PIN, LOW);
  delayMicroseconds(2);

  digitalWrite(TRIG_PIN, HIGH);
  delayMicroseconds(10);
  digitalWrite(TRIG_PIN, LOW);

  unsigned long duration = pulseIn(ECHO_PIN, HIGH, 30000UL);
  float distance = duration * 0.0343f / 2.0f;

  String row = String(timestamp) + ",";

  // Empty distance field means no valid measurement.
  if (duration > 0 && distance >= 2.0f && distance <= 400.0f) {
    row += String(distance, 1);
  }

  row += "\n";

  File file = LittleFS.open(CSV_PATH, "a");

  if (!file) {
    recording = false;
    statusMessage = "Stopped: could not open CSV.";
    return;
  }

  if (file.size() + row.length() > MAX_CSV_BYTES) {
    file.close();
    recording = false;
    statusMessage = "Stopped: storage limit reached. Download the CSV.";
    return;
  }

  size_t written = file.print(row);
  file.close();

  if (written != row.length()) {
    recording = false;
    statusMessage = "Stopped: storage write failed.";
    return;
  }

  Serial.print(row);
}

void setup() {
  Serial.begin(115200);
  Serial.println();

  pinMode(TRIG_PIN, OUTPUT);
  pinMode(ECHO_PIN, INPUT);
  digitalWrite(TRIG_PIN, LOW);

  LittleFSConfig fsConfig;
  fsConfig.setAutoFormat(false);
  LittleFS.setConfig(fsConfig);

  // If mounting fails, this initializes the filesystem by formatting it.
  // Formatting erases any existing files.
  if (!LittleFS.begin()) {
    Serial.println("Filesystem mount failed. Formatting storage...");

    if (!LittleFS.format() || !LittleFS.begin()) {
      Serial.println("Filesystem initialization failed.");
      while (true) {
        delay(1000);
      }
    }
  }

  if (!LittleFS.exists(CSV_PATH) && !createCSV()) {
    Serial.println("Could not create CSV.");
    while (true) {
      delay(1000);
    }
  }

  WiFi.mode(WIFI_STA);
  WiFi.begin(WIFI_NAME, WIFI_PASSWORD);
  WiFi.setAutoReconnect(true);

  Serial.print("Connecting to hotspot");

  while (WiFi.status() != WL_CONNECTED) {
    delay(500);
    Serial.print(".");
  }

  Serial.println();
  Serial.print("Open this address in your browser: http://");
  Serial.println(WiFi.localIP());

  configTime(TIME_ZONE, "pool.ntp.org", "time.nist.gov");

  server.on("/", HTTP_GET, showPage);

  server.on("/start", HTTP_POST, []() {
    if (!clockReady()) {
      statusMessage = "Clock not ready. Check hotspot internet and try again.";
    } else {
      recording = true;
      lastSample = millis();
      statusMessage = "Recording every 0.2 seconds (200 ms).";
      Serial.println("date,time,distance_cm");
    }

    redirectHome();
  });

  server.on("/stop", HTTP_POST, []() {
    recording = false;
    statusMessage = "Recording stopped.";
    redirectHome();
  });

  server.on("/download", HTTP_GET, []() {
    // Stop first so the downloaded file stays consistent.
    recording = false;
    statusMessage = "Recording stopped for CSV download.";

    File file = LittleFS.open(CSV_PATH, "r");

    if (!file) {
      server.send(500, "text/plain", "Could not open CSV.");
      return;
    }

    server.sendHeader(
      "Content-Disposition",
      "attachment; filename=\"distance.csv\""
    );

    server.streamFile(file, "text/csv");
    file.close();
  });

  server.on("/clear", HTTP_POST, []() {
    recording = false;

    statusMessage = createCSV()
      ? "Measurements cleared. Ready to start."
      : "Error: could not clear CSV.";

    redirectHome();
  });

  server.begin();
}

void loop() {
  server.handleClient();

  unsigned long now = millis();

  if (recording && now - lastSample >= SAMPLE_INTERVAL) {
    lastSample = now;
    sampleDistance();
  }
}
