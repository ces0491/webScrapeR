# webScrapeR

Utility functions for web scraping in R using headless Chrome via the chromote package.

## Installation

Install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("ces0491/webScrapeR")
```

### System Requirements

This package uses `chromote` which requires Chrome or Chromium to be installed:

- **Windows/Mac**: Download from [Google Chrome](https://www.google.com/chrome/)
- **Linux**: Install via package manager (e.g., `apt install chromium-browser`)

## Usage

### Basic Connection

```r
library(webScrapeR)

# Connect to a webpage
conn <- connect_session("https://www.r-project.org")

# Always close the session when done
conn$session$close()
```

### Scraping Tables

```r
# Connect to a page with a table
conn <- connect_session("https://example.com/data-table")

# Scrape a table using its xpath
table_data <- scrape_table(conn$session, xpath = "//table[@id='data']")

head(table_data)

conn$session$close()
```

### Downloading Files

```r
# Connect to a page with download links
conn <- connect_session("https://example.com/downloads")

# Download a file by its xpath
download_link(
  conn$session,
  xpath = "//a[@class='download-btn']",
  save_dir = "my_downloads",
  save_as = "data.csv"
)

conn$session$close()
```

### Scraping Highcharts Timeseries

```r
# Connect to a page with a Highcharts chart
conn <- connect_session("https://example.com/chart")

# Extract timeseries data from the chart
chart_data <- scrape_chart_ts(conn$session)

head(chart_data)

conn$session$close()
```

## Functions

| Function | Description |
|----------|-------------|
| `connect_session(url)` | Connect to a URL with a headless Chrome session |
| `scrape_table(session, xpath)` | Scrape an HTML table at the specified xpath |
| `scrape_chart_ts(session)` | Extract timeseries data from Highcharts |
| `download_link(session, xpath, ...)` | Download a file from a link at the specified xpath |

## Migration from v0.0.x

Version 0.1.0 migrates from PhantomJS/webdriver to chromote:

```r
# Old cleanup (v0.0.x)
conn$pjs_process$kill()

# New cleanup (v0.1.0+)
conn$session$close()
```

## License

GPL-3
