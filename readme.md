# FC St. Pauli Ticket Reminder Bot

Ein R-basierter Telegram-Bot für Vorverkaufsinformationen zu Heim- und Auswärtsspielen des FC St. Pauli. Er liest die Ticketshops sowie ergänzende Ticketmeldungen der Vereinswebsite aus und erinnert an den Mitgliederverkauf.

## Funktionsweise

1. Spiel- und Vorverkaufsinformationen abrufen und vereinheitlichen.
2. Spiele mit verfügbarem Vorverkaufsdatum auswählen.
3. Am Vortag sowie am Verkaufstag ab **120 Minuten vor Verkaufsbeginn** erinnern.
4. Erfolgreich bestätigte Nachrichten in `reminder_status.rds` speichern, um unveränderte Erinnerungen nicht erneut zu senden.

## Installation

Benötigt R ab Version 4.1 und folgende Pakete:

```r
install.packages(c("dplyr", "lubridate", "httr", "rvest", "stringr"))
```

## Konfiguration

| Umgebungsvariable | Zweck |
| --- | --- |
| `BOT_TOKEN` | Token des Telegram-Bots |
| `CHAT_ID` | ID des Zielchats |
| `DRY_RUN` | Mit `1` Nachrichten nur protokollieren und den Versandstatus nicht speichern |
| `TEST_BOT` | Mit `1` ausschließlich eine Telegram-Testnachricht senden |
| `BOT_NOW` | Optionaler Testzeitpunkt, z. B. `2026-11-16 12:00:00`, in `Europe/Berlin` |

Zugangsdaten als Umgebungsvariablen oder in einer lokalen, von Git ausgeschlossenen `.Renviron` setzen.

## Start

Im Repository-Verzeichnis ausführen:

```bash
# Vorschau: liest die Webseiten, sendet keine Telegram-Nachrichten
DRY_RUN=1 Rscript Mett_Bot.R

# Regulärer Lauf mit gesetztem BOT_TOKEN und CHAT_ID
Rscript Mett_Bot.R

# Sendet eine echte Testnachricht an den konfigurierten Chat
TEST_BOT=1 Rscript Mett_Bot.R
```

## Automatisierung

Der [GitHub-Actions-Workflow](.github/workflows/main.yml) verwendet die Repository-Secrets `BOT_TOKEN` und `CHAT_ID`. Geplante Läufe starten zwei längere Polling-Blöcke und prüfen darin ungefähr alle fünf Minuten. Der Versandstatus wird im Repository gespeichert; entsprechende automatische Status-Commits gehören zum laufenden Betrieb.

Ein manueller Workflow-Start führt einen einzelnen Bot-Lauf aus.

## Test

Der vorhandene Test prüft die Erkennung von Heim- und Auswärtsspielen aus Ticketmeldungen:

```bash
Rscript tests/test_news_game.R
```

## Grenzen

Die Erkennung hängt von den Texten und der Struktur der Ticketseiten ab. Fehlende oder geänderte Vorverkaufsinformationen können daher nicht zuverlässig erkannt werden. Das Skript ist eine persönliche Automatisierung und kein offizielles Angebot des Vereins.
