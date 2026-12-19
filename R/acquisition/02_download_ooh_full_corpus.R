#!/usr/bin/env Rscript

# Download and parse a longitudinal Occupational Outlook Handbook corpus.
#
# The script discovers the OOH occupation inventory independently for each
# historical wave, queries the Internet Archive for snapshots close to target
# dates, downloads raw HTML, and exports both relational tables and a one-row-
# per-occupation-wave panel with nested JSON fields.

rm(list = ls())
invisible(gc())

required_packages <- c("curl", "data.table", "digest", "jsonlite", "rvest", "xml2")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "Install the missing packages first:\n",
    "install.packages(c(",
    paste(sprintf('"%s"', missing_packages), collapse = ", "),
    "))"
  )
}

library(data.table)
library(rvest)
library(xml2)

get_arg <- function(prefix, default = NULL) {
  args <- commandArgs(trailingOnly = TRUE)
  hit <- args[startsWith(args, prefix)]
  if (length(hit) == 0L) {
    return(default)
  }
  sub(prefix, "", hit[[1L]], fixed = TRUE)
}

get_flag <- function(flag) {
  flag %in% commandArgs(trailingOnly = TRUE)
}

if (get_flag("--help")) {
  cat(paste0(
    "OOH longitudinal corpus downloader\n\n",
    "Main modes:\n",
    "  --years=2015,2024       Selected annual snapshots (default)\n",
    "  --all-web-years         Annual snapshots from 2012 through today\n",
    "  --target-month-day=07-01  Common date used within every year\n",
    "  --max-profiles=N        Limit unique profiles for a pilot\n",
    "  --urls=url1,url2        Download selected occupation URLs\n",
    "  --url-file=path         Read selected occupation URLs from a file\n",
    "  --sleep=SECONDS         Delay between downloads (default: 1)\n",
    "  --max-days-from-target=N  Maximum archive distance (default: 366)\n",
    "  --refresh-index         Redownload archived A-Z indexes\n",
    "  --refresh-html          Redownload profile HTML files\n\n",
    "  --work-dir=PATH        Directory for HTML, indexes and tables\n",
    "  --reparse-only          Rebuild tables from local HTML\n",
    "  --snapshots=FILE        Verified snapshot CSV to use with --reparse-only\n\n",
    "The complete comparable tab-based web series begins in 2012.\n"
  ))
  quit(status = 0L)
}

parse_years <- function(x) {
  years <- suppressWarnings(as.integer(strsplit(x, ",", fixed = TRUE)[[1L]]))
  if (length(years) == 0L || any(is.na(years))) {
    stop("Invalid --years argument. Example: --years=2015,2024")
  }
  years
}

parse_integer <- function(x, default = NA_integer_) {
  if (is.null(x)) {
    return(default)
  }
  value <- suppressWarnings(as.integer(x))
  if (is.na(value) || value < 1L) {
    stop("Invalid positive integer argument: ", x)
  }
  value
}

parse_numeric <- function(x, default) {
  if (is.null(x)) {
    return(default)
  }
  value <- suppressWarnings(as.numeric(x))
  if (is.na(value) || value < 0) {
    stop("Invalid non-negative numeric argument: ", x)
  }
  value
}

YEARS <- parse_years(get_arg("--years=", "2015,2024"))
if (get_flag("--all-web-years")) {
  YEARS <- 2012:as.integer(format(Sys.Date(), "%Y"))
}
TARGET_MONTH_DAY <- get_arg("--target-month-day=", "07-01")
MAX_PROFILES <- parse_integer(get_arg("--max-profiles="), NA_integer_)
SLEEP_SECONDS <- parse_numeric(get_arg("--sleep=", NULL), 1)
MAX_DAYS_FROM_TARGET <- parse_integer(get_arg("--max-days-from-target="), 366L)
REFRESH_INDEX <- get_flag("--refresh-index")
REFRESH_HTML <- get_flag("--refresh-html")
REPARSE_ONLY <- get_flag("--reparse-only")
URLS_ARG <- get_arg("--urls=", NULL)
URL_FILE <- get_arg("--url-file=", NULL)

WORK_DIR <- get_arg("--work-dir=", "output/source_audit/ooh")
SNAPSHOTS <- get_arg("--snapshots=", NULL)
if (!is.null(SNAPSHOTS) && !REPARSE_ONLY)
  stop("--snapshots requires --reparse-only")
if (REPARSE_ONLY && REFRESH_HTML)
  stop("--reparse-only requires local HTML")
INDEX_DIR <- file.path(WORK_DIR, "index")
HTML_DIR <- file.path(WORK_DIR, "html")
OUT_DIR <- file.path(WORK_DIR, "tables")
dir.create(INDEX_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(HTML_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

TARGET_DATES <- as.Date(sprintf("%s-%s", YEARS, TARGET_MONTH_DAY))
if (any(is.na(TARGET_DATES))) {
  stop("Invalid target dates from --years and --target-month-day.")
}

safe_name <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

clean_text <- function(x) {
  if (length(x) == 0L) {
    return(character())
  }
  x <- gsub("\u00a0", " ", x, fixed = TRUE)
  x <- gsub("[[:space:]]+", " ", x)
  trimws(x)
}

word_count <- function(x) {
  ifelse(
    is.na(x) | !nzchar(x),
    0L,
    lengths(strsplit(x, "\\s+"))
  )
}

request_text <- function(url, max_tries = 5L) {
  handle <- curl::new_handle(
    useragent = paste0(
      "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 ",
      "(KHTML, like Gecko) Chrome/126.0 Safari/537.36"
    ),
    httpheader = c(
      "Accept" = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
      "Accept-Language" = "en-US,en;q=0.9"
    ),
    connecttimeout = 30L,
    timeout = 120L,
    followlocation = TRUE
  )

  last_error <- NULL
  for (attempt in seq_len(max_tries)) {
    response <- tryCatch(
      curl::curl_fetch_memory(url, handle = handle),
      error = function(e) e
    )
    if (!inherits(response, "error") && response$status_code < 400L) {
      return(rawToChar(response$content))
    }
    last_error <- if (inherits(response, "error")) {
      conditionMessage(response)
    } else {
      paste("HTTP", response$status_code)
    }
    if (attempt < max_tries) {
      Sys.sleep(min(2^(attempt - 1L), 30))
    }
  }
  stop(last_error, " for ", url)
}

read_or_download <- function(url, file, refresh = FALSE) {
  if (!refresh && file.exists(file) && file.info(file)$size > 0L) {
    return(readLines(file, warn = FALSE, encoding = "UTF-8"))
  }
  html <- request_text(url)
  writeLines(html, file, useBytes = TRUE)
  Sys.sleep(SLEEP_SECONDS)
  html
}

normalize_ooh_url <- function(url) {
  url <- trimws(url)
  url <- sub("#.*$", "", url)
  url <- sub("\\?.*$", "", url)
  url <- sub("^http://", "https://", url)
  url <- sub("^https://www\\.bls\\.gov:80/", "https://www.bls.gov/", url)
  url <- sub("^https://www\\.bls\\.gov/", "https://www.bls.gov/", url)
  tolower(url)
}

profiles_from_urls <- function(urls) {
  urls <- normalize_ooh_url(urls)
  urls <- urls[
    grepl("^https://www\\.bls\\.gov/ooh/[^/]+/[^/]+\\.htm$", urls)
  ]
  if (length(urls) == 0L) {
    stop("No valid OOH occupation profile URLs were provided.")
  }
  profiles <- data.table(original_url = unique(urls))
  profiles[, `:=`(
    category = sub("^https://www\\.bls\\.gov/ooh/([^/]+)/.*$", "\\1", original_url),
    slug = sub("^https://www\\.bls\\.gov/ooh/[^/]+/(.*)\\.htm$", "\\1", original_url)
  )]
  profiles[, `:=`(
    profile_id = paste(category, slug, sep = "/"),
    profile_label = tools::toTitleCase(gsub("-", " ", slug)),
    alternate_titles = NA_character_
  )]
  setcolorder(profiles, c(
    "profile_id", "profile_label", "alternate_titles",
    "category", "slug", "original_url"
  ))
  setorder(profiles, category, profile_label)
  profiles
}

discover_current_profiles <- function() {
  index_url <- "https://www.bls.gov/ooh/a-z-index.htm"
  index_file <- file.path(INDEX_DIR, "a-z-index.html")
  tryCatch(
    read_or_download(index_url, index_file, refresh = REFRESH_INDEX),
    error = function(e) {
      message("  Direct BLS index download failed: ", conditionMessage(e))
      message("  Falling back to an archived A-Z index snapshot")
      cdx <- query_cdx(index_url, max(YEARS), max(YEARS))
      if (nrow(cdx) == 0L) {
        stop("Could not retrieve BLS A-Z index directly or from Wayback.")
      }
      snap <- choose_snapshots(cdx, max(TARGET_DATES))[1L]
      archived_index_url <- paste0(
        "https://web.archive.org/web/",
        snap$timestamp,
        "id_/",
        snap$original
      )
      html <- request_text(archived_index_url)
      writeLines(html, index_file, useBytes = TRUE)
      Sys.sleep(SLEEP_SECONDS)
    }
  )

  doc <- read_html(index_file)
  links <- xml_find_all(doc, "//a[@href]")
  href <- trimws(xml_attr(links, "href"))
  text <- clean_text(xml_text(links))
  href <- xml2::url_absolute(href, index_url)
  href <- normalize_ooh_url(href)

  profiles <- data.table(profile_label = text, original_url = href)
  profiles <- profiles[
    grepl("^https://www\\.bls\\.gov/ooh/[^/]+/[^/]+\\.htm$", original_url)
  ]
  profiles <- profiles[
    !grepl(
      "/(a-z-index|about|contact|faq|home|mobile|occupation-finder|print)/",
      original_url
    )
  ]
  profiles <- profiles[nzchar(profile_label)]
  profiles[, `:=`(
    category = sub("^https://www\\.bls\\.gov/ooh/([^/]+)/.*$", "\\1", original_url),
    slug = sub("^https://www\\.bls\\.gov/ooh/[^/]+/(.*)\\.htm$", "\\1", original_url)
  )]
  profiles[, profile_id := paste(category, slug, sep = "/")]
  profiles[, alternate_titles := paste(unique(profile_label), collapse = "; "), by = original_url]
  profiles <- profiles[
    ,
    .(
      profile_id = profile_id[1L],
      profile_label = profile_label[.N],
      alternate_titles = alternate_titles[1L],
      category = category[1L],
      slug = slug[1L]
    ),
    by = original_url
  ]
  setcolorder(profiles, c(
    "profile_id", "profile_label", "alternate_titles",
    "category", "slug", "original_url"
  ))
  setorder(profiles, category, profile_label)

  if (!is.na(MAX_PROFILES)) {
    profiles <- profiles[seq_len(min(.N, MAX_PROFILES))]
  }
  profiles
}

profiles_from_index <- function(index_file, index_url) {
  doc <- read_html(index_file)
  links <- xml_find_all(doc, "//a[@href]")
  href <- trimws(xml_attr(links, "href"))
  href <- normalize_ooh_url(xml2::url_absolute(href, index_url))
  label <- clean_text(xml_text(links))

  profiles <- data.table(profile_label = label, original_url = href)
  profiles <- profiles[
    grepl("^https://www\\.bls\\.gov/ooh/[^/]+/[^/]+\\.htm$", original_url)
  ]
  profiles <- profiles[
    !grepl(
      "/(a-z-index|about|contact|faq|home|mobile|occupation-finder|print)/",
      original_url
    ) & nzchar(profile_label)
  ]
  profiles[, `:=`(
    category = sub("^https://www\\.bls\\.gov/ooh/([^/]+)/.*$", "\\1", original_url),
    slug = sub("^https://www\\.bls\\.gov/ooh/[^/]+/(.*)\\.htm$", "\\1", original_url)
  )]
  profiles[, profile_id := paste(category, slug, sep = "/")]
  profiles[, alternate_titles := paste(unique(profile_label), collapse = "; "), by = original_url]
  profiles <- profiles[, .(
    profile_id = profile_id[1L],
    profile_label = profile_label[.N],
    alternate_titles = alternate_titles[1L],
    category = category[1L],
    slug = slug[1L]
  ), by = original_url]
  setcolorder(profiles, c(
    "profile_id", "profile_label", "alternate_titles",
    "category", "slug", "original_url"
  ))
  setorder(profiles, category, profile_label)
  profiles
}

discover_historical_profiles <- function(target_date) {
  target_year <- as.integer(format(target_date, "%Y"))
  index_url <- "https://www.bls.gov/ooh/a-z-index.htm"
  cdx <- query_cdx(index_url, target_year, target_year)
  snapshot <- choose_snapshots(cdx, target_date)
  if (nrow(snapshot) == 0L || snapshot$days_from_target > MAX_DAYS_FROM_TARGET) {
    stop("No archived OOH A-Z index close to ", target_date)
  }

  archived_url <- paste0(
    "https://web.archive.org/web/", snapshot$timestamp, "id_/", snapshot$original
  )
  index_file <- file.path(
    INDEX_DIR,
    paste0("a-z-index_", target_year, "_", snapshot$timestamp, ".html")
  )
  if (REFRESH_INDEX || !file.exists(index_file) || file.info(index_file)$size == 0L) {
    html <- request_text(archived_url)
    writeLines(html, index_file, useBytes = TRUE)
    Sys.sleep(SLEEP_SECONDS)
  }

  out <- profiles_from_index(index_file, index_url)
  out[, `:=`(
    inventory_target_year = target_year,
    inventory_target_date = target_date,
    inventory_snapshot_timestamp = snapshot$timestamp,
    inventory_snapshot_date = snapshot$snapshot_date,
    inventory_days_from_target = snapshot$days_from_target,
    inventory_archived_url = archived_url
  )]
  out
}

query_cdx <- function(original_url, from_year, to_year) {
  cdx_url <- paste0(
    "https://web.archive.org/cdx/search/cdx?",
    paste0(
      c(
        paste0("url=", URLencode(original_url, reserved = TRUE)),
        "output=json",
        "fl=timestamp,original,statuscode,mimetype,digest",
        "filter=statuscode:200",
        "filter=mimetype:text/html",
        paste0("from=", from_year - 1L),
        paste0("to=", to_year + 1L),
        "collapse=digest"
      ),
      collapse = "&"
    )
  )

  raw <- request_text(cdx_url)
  parsed <- jsonlite::fromJSON(raw, simplifyVector = TRUE)
  if (length(parsed) == 0L || nrow(parsed) < 2L) {
    return(data.table())
  }

  out <- as.data.table(parsed[-1L, , drop = FALSE])
  setnames(out, parsed[1L, ])
  out[, snapshot_date := as.Date(substr(timestamp, 1L, 8L), "%Y%m%d")]
  out[!is.na(snapshot_date)]
}

choose_snapshots <- function(cdx, target_dates) {
  if (nrow(cdx) == 0L) {
    return(data.table())
  }
  rbindlist(lapply(target_dates, function(target_date) {
    z <- copy(cdx)
    z[, target_date := target_date]
    z[, target_year := as.integer(format(target_date, "%Y"))]
    z[, days_from_target := abs(as.integer(snapshot_date - target_date))]
    setorder(z, days_from_target, snapshot_date, timestamp)
    z[1L]
  }), fill = TRUE)
}

remove_noise <- function(node) {
  xml_remove(xml_find_all(
    node,
    paste0(
      ".//script | .//style | .//noscript | .//svg | .//form | ",
      ".//*[contains(concat(' ', normalize-space(@class), ' '), ' noprint ')] | ",
      ".//*[contains(concat(' ', normalize-space(@class), ' '), ' social-media ')]"
    )
  ))
  invisible(node)
}

extract_last_modified <- function(doc) {
  page_text <- clean_text(xml_text(doc))
  hit <- regmatches(
    page_text,
    regexpr("Last modified date: [A-Za-z]+ [0-9]{1,2}, [0-9]{4}", page_text)
  )
  if (length(hit) == 0L || !nzchar(hit)) {
    return(NA_character_)
  }
  sub("^Last modified date: ", "", hit)
}

extract_soc_codes <- function(text) {
  codes <- unlist(regmatches(text, gregexpr("[0-9]{2}-[0-9]{4}", text)))
  paste(unique(codes), collapse = ";")
}

tab_label_for_id <- function(doc, tab_id) {
  xpath <- paste0("//a[contains(@href, '#", tab_id, "')]")
  label <- clean_text(xml_text(xml_find_first(doc, xpath)))
  if (length(label) == 0L || is.na(label) || !nzchar(label)) {
    label <- gsub("-", " ", tab_id)
  }
  label
}

parse_tab_nodes <- function(doc) {
  nodes <- xml_find_all(doc, "//*[@id]")
  ids <- xml_attr(nodes, "id")
  keep <- grepl("^tab-[0-9]+$", ids)
  nodes <- nodes[keep]
  ids <- ids[keep]
  if (length(nodes) == 0L) {
    legacy_nodes <- xml_find_all(
      doc,
      ".//*[@id='panes']/div"
    )
    legacy_links <- xml_find_all(
      doc,
      ".//ul[@id='tabs']//a[starts-with(@href, '#tab-')]"
    )
    if (length(legacy_nodes) > 0L && length(legacy_links) > 0L) {
      n <- min(length(legacy_nodes), length(legacy_links))
      legacy_ids <- sub("^#", "", xml_attr(legacy_links[seq_len(n)], "href"))
      return(list(
        nodes = as.list(legacy_nodes[seq_len(n)]),
        ids = legacy_ids
      ))
    }
    main <- xml_find_first(doc, "//main | //*[@id='bodytext'] | //body")
    return(list(nodes = list(main), ids = "full-page"))
  }
  ord <- order(suppressWarnings(as.integer(sub("^tab-", "", ids))))
  list(nodes = as.list(nodes[ord]), ids = ids[ord])
}

extract_primary_soc_codes <- function(doc) {
  projection_tables <- xml_find_all(
    doc,
    paste0(
      ".//table[.//caption[contains(",
      "translate(normalize-space(.), 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', ",
      "'abcdefghijklmnopqrstuvwxyz'), 'employment projections data')]]"
    )
  )
  text <- if (length(projection_tables) > 0L) {
    clean_text(paste(xml_text(projection_tables), collapse = " "))
  } else {
    onet_links <- xml_find_all(
      doc,
      ".//a[contains(@href, 'onetonline.org/link/summary/')]"
    )
    paste(xml_attr(onet_links, "href"), collapse = " ")
  }
  codes <- unique(unlist(regmatches(
    text,
    gregexpr("(?<![0-9])[0-9]{2}-[0-9]{4}(?![0-9])", text, perl = TRUE)
  )))
  paste(codes, collapse = ";")
}

extract_sections_for_tab <- function(tab_node) {
  blocks <- xml_find_all(tab_node, ".//h2 | .//h3 | .//h4 | .//p | .//li")
  if (length(blocks) == 0L) {
    text <- clean_text(xml_text(tab_node))
    return(data.table(
      section_order = 1L,
      heading_level = NA_integer_,
      heading_text = NA_character_,
      section_text = text,
      n_words = word_count(text)
    ))
  }

  rows <- list()
  current_heading <- NA_character_
  current_level <- NA_integer_
  current_text <- character()
  section_order <- 0L

  flush <- function() {
    if (length(current_text) == 0L) {
      return(NULL)
    }
    text <- clean_text(paste(current_text, collapse = " "))
    if (!nzchar(text)) {
      return(NULL)
    }
    data.table(
      section_order = section_order,
      heading_level = current_level,
      heading_text = current_heading,
      section_text = text,
      n_words = word_count(text)
    )
  }

  for (node in blocks) {
    name <- xml_name(node)
    text <- clean_text(xml_text(node))
    if (!nzchar(text)) {
      next
    }
    if (grepl("^h[2-4]$", name)) {
      row <- flush()
      if (!is.null(row)) {
        rows[[length(rows) + 1L]] <- row
      }
      section_order <- section_order + 1L
      current_heading <- text
      current_level <- as.integer(sub("h", "", name, fixed = TRUE))
      current_text <- character()
    } else {
      if (section_order == 0L) {
        section_order <- 1L
      }
      current_text <- c(current_text, text)
    }
  }
  row <- flush()
  if (!is.null(row)) {
    rows[[length(rows) + 1L]] <- row
  }

  rbindlist(rows, fill = TRUE)
}

classify_link <- function(tab_label, href) {
  if (grepl("onetonline\\.org", href)) {
    return("onet")
  }
  if (grepl("data\\.bls\\.gov|bls\\.gov/oes|bls\\.gov/oes/", href)) {
    return("bls_data")
  }
  if (grepl("projectionscentral|careeronestop", href)) {
    return("state_area_data")
  }
  if (grepl("/ooh/[^/]+/[^/]+\\.htm", href) && grepl("similar", tab_label, ignore.case = TRUE)) {
    return("similar_occupation")
  }
  if (grepl("^https://www\\.bls\\.gov/ooh/", href)) {
    return("internal_ooh")
  }
  "external"
}

normalize_archived_href <- function(href) {
  href <- URLdecode(href)
  href <- sub(
    "^https?://web\\.archive\\.org/web/[0-9]+[a-z_]*?/",
    "",
    href
  )
  href <- sub(
    "^https?://web\\.archive\\.org/ooh/",
    "https://www.bls.gov/ooh/",
    href
  )
  href <- sub("^http://", "https://", href)
  href
}

parse_profile <- function(html_file, base_url) {
  doc <- read_html(html_file)
  main <- xml_find_first(doc, "//main | //*[@id='bodytext'] | //body")
  if (inherits(main, "xml_missing")) {
    main <- xml_find_first(doc, "//body")
  }
  remove_noise(main)

  title <- xml_find_first(main, ".//h1")
  parsed_title <- if (inherits(title, "xml_missing")) {
    NA_character_
  } else {
    clean_text(xml_text(title))
  }

  tab_info <- parse_tab_nodes(main)
  tabs <- list()
  sections <- list()
  table_meta <- list()
  table_cells <- list()
  links <- list()
  images <- list()

  for (i in seq_along(tab_info$nodes)) {
    tab_node <- tab_info$nodes[[i]]
    tab_id <- tab_info$ids[[i]]
    tab_label <- tab_label_for_id(main, tab_id)
    tab_order <- i
    remove_noise(tab_node)

    tab_text <- clean_text(xml_text(tab_node))
    tabs[[length(tabs) + 1L]] <- data.table(
      tab_id = tab_id,
      tab_order = tab_order,
      tab_label = tab_label,
      tab_text = tab_text,
      n_words = word_count(tab_text)
    )

    tab_sections <- extract_sections_for_tab(tab_node)
    if (nrow(tab_sections) > 0L) {
      tab_sections[, `:=`(
        tab_id = tab_id,
        tab_order = tab_order,
        tab_label = tab_label
      )]
      sections[[length(sections) + 1L]] <- tab_sections
    }

    html_tables <- xml_find_all(tab_node, ".//table")
    if (length(html_tables) > 0L) {
      parsed_tables <- rvest::html_table(tab_node, fill = TRUE)
      for (j in seq_along(parsed_tables)) {
        tbl <- as.data.table(parsed_tables[[j]])
        table_id <- paste(tab_id, j, sep = "_table_")
        caption <- if (j <= length(html_tables)) {
          clean_text(xml_text(xml_find_first(html_tables[[j]], ".//caption")))
        } else {
          NA_character_
        }
        table_meta[[length(table_meta) + 1L]] <- data.table(
          table_id = table_id,
          tab_id = tab_id,
          tab_order = tab_order,
          tab_label = tab_label,
          table_order = j,
          caption = ifelse(nzchar(caption), caption, NA_character_),
          n_rows = nrow(tbl),
          n_cols = ncol(tbl)
        )
        if (nrow(tbl) > 0L && ncol(tbl) > 0L) {
          matrix_tbl <- as.matrix(tbl)
          cells <- CJ(
            row_index = seq_len(nrow(matrix_tbl)),
            col_index = seq_len(ncol(matrix_tbl))
          )
          cells[, cell_text := clean_text(matrix_tbl[cbind(row_index, col_index)])]
          cells[, table_id := table_id]
          table_cells[[length(table_cells) + 1L]] <- cells[
            !is.na(cell_text) & nzchar(cell_text),
            .(table_id, row_index, col_index, cell_text)
          ]
        }
      }
    }

    link_nodes <- xml_find_all(tab_node, ".//a[@href]")
    if (length(link_nodes) > 0L) {
      href <- xml2::url_absolute(xml_attr(link_nodes, "href"), base_url)
      text <- clean_text(xml_text(link_nodes))
      link_dt <- data.table(
        tab_id = tab_id,
        tab_order = tab_order,
        tab_label = tab_label,
        link_order = seq_along(href),
        link_text = text,
        href = href
      )
      link_dt <- link_dt[nzchar(href)]
      link_dt[, normalized_href := normalize_archived_href(href)]
      link_dt[, relation_type := mapply(classify_link, tab_label, normalized_href)]
      link_dt[, related_profile_id := fifelse(
        grepl("^https://www\\.bls\\.gov/ooh/[^/]+/[^/]+\\.htm", normalized_href),
        sub(
          "^https://www\\.bls\\.gov/ooh/([^/]+)/([^/?#]+)\\.htm.*$",
          "\\1/\\2",
          normalized_href
        ),
        NA_character_
      )]
      links[[length(links) + 1L]] <- link_dt
    }

    image_nodes <- xml_find_all(tab_node, ".//img[@src]")
    if (length(image_nodes) > 0L) {
      image_dt <- data.table(
        tab_id = tab_id,
        tab_order = tab_order,
        tab_label = tab_label,
        image_order = seq_along(image_nodes),
        src = xml2::url_absolute(xml_attr(image_nodes, "src"), base_url),
        alt_text = clean_text(xml_attr(image_nodes, "alt")),
        title = clean_text(xml_attr(image_nodes, "title"))
      )
      image_dt[, normalized_src := normalize_archived_href(src)]
      images[[length(images) + 1L]] <- image_dt
    }
  }

  list(
    meta = data.table(
      parsed_title = parsed_title,
      last_modified = extract_last_modified(main),
      primary_soc_codes = extract_primary_soc_codes(main),
      soc_codes_in_page = extract_soc_codes(clean_text(xml_text(main)))
    ),
    tabs = rbindlist(tabs, fill = TRUE),
    sections = rbindlist(sections, fill = TRUE),
    tables = rbindlist(table_meta, fill = TRUE),
    table_cells = rbindlist(table_cells, fill = TRUE),
    links = rbindlist(links, fill = TRUE),
    images = rbindlist(images, fill = TRUE)
  )
}

provided_urls <- character()
if (!is.null(URLS_ARG)) {
  provided_urls <- c(provided_urls, strsplit(URLS_ARG, ",", fixed = TRUE)[[1L]])
}
if (!is.null(URL_FILE)) {
  if (!file.exists(URL_FILE)) {
    stop("URL file does not exist: ", URL_FILE)
  }
  provided_urls <- c(provided_urls, readLines(URL_FILE, warn = FALSE))
}
provided_urls <- trimws(provided_urls)
provided_urls <- provided_urls[nzchar(provided_urls)]

if (REPARSE_ONLY) {
  message("\n>>> Rebuilding structured outputs from cached HTML")
  if (!is.null(SNAPSHOTS)) {
    selected <- fread(SNAPSHOTS, colClasses = "character")
    required <- c("filename", "year", "profile_id", "url", "sha256")
    stopifnot(all(required %in% names(selected)), !anyDuplicated(selected$filename),
              all(grepl("^[a-z0-9_]+_[0-9]{4}_[0-9]{14}[.]html$", selected$filename)),
              all(grepl("^https://web[.]archive[.]org/web/[0-9]{14}id_/", selected$url)))
    if (!all(grepl("^[0-9a-f]{64}$", selected$sha256)))
      stop("Invalid SHA-256 in the verified snapshot list")
    paths <- file.path(HTML_DIR, selected$filename)
    if (!all(file.exists(paths))) stop("Missing verified HTML: ", paths[!file.exists(paths)][1L])
    digests <- vapply(paths, digest::digest, character(1L), algo = "sha256", file = TRUE)
    if (!all(unname(digests) == selected$sha256)) stop("Verified HTML has changed")
    original_urls <- sub("^https://web[.]archive[.]org/web/[0-9]{14}id_/", "", selected$url)
    pages <- profiles_from_urls(sub("[.]htm/$", ".htm", original_urls, ignore.case=TRUE))
    profile_targets <- cbind(
      selected[, .(archived_url=url, html_file=paths, target_year=as.integer(year),
                   snapshot_timestamp=sub("^.*_([0-9]{14})[.]html$", "\\1", filename))],
      pages[match(selected$profile_id, safe_name(pages$profile_id))]
    )
    stopifnot(!anyNA(profile_targets$profile_id))
    profile_targets[, `:=`(
      target_date=as.Date(paste0(target_year, "-", TARGET_MONTH_DAY)),
      snapshot_date=as.Date(substr(snapshot_timestamp,1L,8L), "%Y%m%d")
    )]
    profile_targets[, days_from_target := abs(as.integer(snapshot_date-target_date))]
  } else {
    coverage_file <- file.path(OUT_DIR, "02_archive_coverage.csv")
    if (!file.exists(coverage_file))
      stop("--reparse-only requires the previous coverage CSV or --snapshots")
    profile_targets <- fread(coverage_file, colClasses = c(snapshot_timestamp = "character"))[
      available == TRUE & !is.na(html_file)
    ]
    profile_targets[, html_file := file.path(HTML_DIR, basename(html_file))]
    if (!all(file.exists(profile_targets$html_file))) stop("Missing local HTML listed in the coverage CSV")
  }
  if (!nrow(profile_targets)) stop("No local HTML selected for parsing")
  profiles <- profile_targets[, .(
    profile_label = profile_label[.N],
    alternate_titles = paste(unique(profile_label), collapse = "; "),
    category = category[.N],
    slug = slug[.N]
  ), by = .(profile_id, original_url)]
  setcolorder(profiles, c(
    "profile_id", "profile_label", "alternate_titles",
    "category", "slug", "original_url"
  ))
  if (!is.na(MAX_PROFILES)) {
    profiles <- profiles[seq_len(min(.N, MAX_PROFILES))]
    profile_targets <- profile_targets[profile_id %chin% profiles$profile_id]
  }
} else if (length(provided_urls) > 0L) {
  message("\n>>> Using user-provided OOH occupation profile URLs")
  profiles <- profiles_from_urls(provided_urls)
  if (!is.na(MAX_PROFILES)) {
    profiles <- profiles[seq_len(min(.N, MAX_PROFILES))]
  }
  profile_targets <- merge(
    copy(profiles)[, join_key := 1L],
    data.table(
      join_key = 1L,
      target_year = YEARS,
      target_date = TARGET_DATES
    ),
    by = "join_key",
    allow.cartesian = TRUE
  )
  profile_targets[, join_key := NULL]
} else {
  message("\n>>> Discovering the occupation inventory for each historical wave")
  historical_inventories <- lapply(TARGET_DATES, function(target_date) {
    message("  Historical A-Z index near ", target_date)
    tryCatch(
      discover_historical_profiles(target_date),
      error = function(e) {
        message("  Historical inventory error: ", conditionMessage(e))
        data.table()
      }
    )
  })
  profile_year_inventory <- rbindlist(historical_inventories, fill = TRUE)
  if (nrow(profile_year_inventory) == 0L) {
    stop("No historical occupation inventories could be recovered.")
  }
  profiles <- profile_year_inventory[, .(
    profile_label = profile_label[.N],
    alternate_titles = paste(unique(alternate_titles), collapse = "; "),
    category = category[.N],
    slug = slug[.N]
  ), by = .(profile_id, original_url)]
  setcolorder(profiles, c(
    "profile_id", "profile_label", "alternate_titles",
    "category", "slug", "original_url"
  ))
  setorder(profiles, category, profile_label)
  if (!is.na(MAX_PROFILES)) {
    profiles <- profiles[seq_len(min(.N, MAX_PROFILES))]
  }
  profile_targets <- profile_year_inventory[profile_id %chin% profiles$profile_id]
  profile_targets[, `:=`(
    target_year = inventory_target_year,
    target_date = inventory_target_date
  )]
}
if (!REPARSE_ONLY) {
  fwrite(
    profile_targets,
    file.path(OUT_DIR, "01_profile_year_inventory.csv"),
    na = ""
  )
}
fwrite(profiles, file.path(OUT_DIR, "01_profile_inventory_union.csv"), na = "")
message("Profiles discovered: ", nrow(profiles))
message("Occupation-wave targets: ", nrow(profile_targets))

coverage_rows <- list()
page_meta_rows <- list()
tab_rows <- list()
section_rows <- list()
table_rows <- list()
table_cell_rows <- list()
link_rows <- list()
image_rows <- list()

for (p in seq_len(nrow(profile_targets))) {
  profile <- profile_targets[p]
  message(sprintf(
    "\n[%d/%d] %s (%d)",
    p, nrow(profile_targets), profile$profile_label, profile$target_year
  ))

  if (REPARSE_ONLY) {
    snapshots <- data.table(
      timestamp = profile$snapshot_timestamp,
      original = profile$original_url,
      snapshot_date = as.Date(profile$snapshot_date),
      target_date = as.Date(profile$target_date),
      target_year = profile$target_year,
      days_from_target = profile$days_from_target
    )
  } else {
    cdx <- tryCatch(
      query_cdx(profile$original_url, profile$target_year, profile$target_year),
      error = function(e) {
        message("  CDX error: ", conditionMessage(e))
        data.table()
      }
    )
    snapshots <- choose_snapshots(cdx, profile$target_date)
  }

  if (nrow(snapshots) == 0L) {
    coverage_rows[[length(coverage_rows) + 1L]] <- data.table(
      profile_id = profile$profile_id,
      profile_label = profile$profile_label,
      category = profile$category,
      slug = profile$slug,
      original_url = profile$original_url,
      target_year = profile$target_year,
      target_date = profile$target_date,
      available = FALSE,
      snapshot_timestamp = NA_character_,
      snapshot_date = as.Date(NA),
      days_from_target = NA_integer_,
      archived_url = NA_character_,
      html_file = NA_character_,
      parse_ok = FALSE,
      error = "No archived snapshots returned by CDX"
    )
    next
  }

  for (s in seq_len(nrow(snapshots))) {
    snap <- snapshots[s]
    archived_url <- paste0(
      "https://web.archive.org/web/",
      snap$timestamp,
      "id_/",
      snap$original
    )
    html_file <- file.path(
      HTML_DIR,
      paste0(
        safe_name(profile$profile_id), "_",
        snap$target_year, "_",
        snap$timestamp, ".html"
      )
    )

    if (REPARSE_ONLY) {
      archived_url <- profile$archived_url
      html_file <- profile$html_file
    }

    if (snap$days_from_target > MAX_DAYS_FROM_TARGET) {
      coverage_rows[[length(coverage_rows) + 1L]] <- data.table(
        profile_id = profile$profile_id,
        profile_label = profile$profile_label,
        category = profile$category,
        slug = profile$slug,
        original_url = profile$original_url,
        target_year = snap$target_year,
        target_date = snap$target_date,
        available = FALSE,
        snapshot_timestamp = snap$timestamp,
        snapshot_date = snap$snapshot_date,
        days_from_target = snap$days_from_target,
        archived_url = archived_url,
        html_file = NA_character_,
        parse_ok = FALSE,
        error = paste0(
          "Nearest archived snapshot is more than ",
          MAX_DAYS_FROM_TARGET,
          " days from target date"
        )
      )
      next
    }

    parsed <- NULL
    error_text <- NA_character_
    tryCatch({
      if (REFRESH_HTML || !file.exists(html_file) || file.info(html_file)$size == 0L) {
        if (REPARSE_ONLY) stop("Missing or empty local HTML: ", html_file)
        html <- request_text(archived_url)
        writeLines(html, html_file, useBytes = TRUE)
        Sys.sleep(SLEEP_SECONDS)
      }
      parsed <- parse_profile(html_file, archived_url)
    }, error = function(e) {
      error_text <<- conditionMessage(e)
    })

    parse_ok <- !is.null(parsed) &&
      nrow(parsed$tabs) > 0L &&
      sum(parsed$tabs$n_words, na.rm = TRUE) >= 80L

    base <- data.table(
      profile_id = profile$profile_id,
      profile_label = profile$profile_label,
      category = profile$category,
      slug = profile$slug,
      original_url = profile$original_url,
      target_year = snap$target_year,
      target_date = snap$target_date,
      available = TRUE,
      snapshot_timestamp = snap$timestamp,
      snapshot_date = snap$snapshot_date,
      days_from_target = snap$days_from_target,
      archived_url = archived_url,
      html_file = html_file
    )

    coverage_rows[[length(coverage_rows) + 1L]] <- cbind(
      base,
      data.table(parse_ok = parse_ok, error = error_text)
    )

    if (parse_ok) {
      page_meta_rows[[length(page_meta_rows) + 1L]] <- cbind(base, parsed$meta)

      if (nrow(parsed$tabs) > 0L) {
        tab_rows[[length(tab_rows) + 1L]] <- cbind(base, parsed$tabs)
      }
      if (nrow(parsed$sections) > 0L) {
        section_rows[[length(section_rows) + 1L]] <- cbind(base, parsed$sections)
      }
      if (nrow(parsed$tables) > 0L) {
        table_rows[[length(table_rows) + 1L]] <- cbind(base, parsed$tables)
      }
      if (nrow(parsed$table_cells) > 0L) {
        table_cell_rows[[length(table_cell_rows) + 1L]] <- cbind(base, parsed$table_cells)
      }
      if (nrow(parsed$links) > 0L) {
        link_rows[[length(link_rows) + 1L]] <- cbind(base, parsed$links)
      }
      if (nrow(parsed$images) > 0L) {
        image_rows[[length(image_rows) + 1L]] <- cbind(base, parsed$images)
      }
    }
  }

  if (p %% 25L == 0L) {
    message("  Writing checkpoint after ", p, " occupation-wave targets")
    fwrite(rbindlist(coverage_rows, fill = TRUE), file.path(OUT_DIR, "02_archive_coverage.csv"), na = "")
    fwrite(rbindlist(page_meta_rows, fill = TRUE), file.path(OUT_DIR, "03_page_metadata.csv"), na = "")
    fwrite(rbindlist(tab_rows, fill = TRUE), file.path(OUT_DIR, "04_tabs.csv"), na = "")
    fwrite(rbindlist(section_rows, fill = TRUE), file.path(OUT_DIR, "05_sections.csv"), na = "")
    fwrite(rbindlist(table_rows, fill = TRUE), file.path(OUT_DIR, "06_tables.csv"), na = "")
    fwrite(rbindlist(table_cell_rows, fill = TRUE), file.path(OUT_DIR, "07_table_cells.csv"), na = "")
    fwrite(rbindlist(link_rows, fill = TRUE), file.path(OUT_DIR, "08_links.csv"), na = "")
    fwrite(rbindlist(image_rows, fill = TRUE), file.path(OUT_DIR, "09_images.csv"), na = "")
  }
}

coverage <- rbindlist(coverage_rows, fill = TRUE)
page_meta <- rbindlist(page_meta_rows, fill = TRUE)
tabs <- rbindlist(tab_rows, fill = TRUE)
sections <- rbindlist(section_rows, fill = TRUE)
tables <- rbindlist(table_rows, fill = TRUE)
table_cells <- rbindlist(table_cell_rows, fill = TRUE)
links <- rbindlist(link_rows, fill = TRUE)
images <- rbindlist(image_rows, fill = TRUE)

fwrite(coverage, file.path(OUT_DIR, "02_archive_coverage.csv"), na = "")
fwrite(page_meta, file.path(OUT_DIR, "03_page_metadata.csv"), na = "")
fwrite(tabs, file.path(OUT_DIR, "04_tabs.csv"), na = "")
fwrite(sections, file.path(OUT_DIR, "05_sections.csv"), na = "")
fwrite(tables, file.path(OUT_DIR, "06_tables.csv"), na = "")
fwrite(table_cells, file.path(OUT_DIR, "07_table_cells.csv"), na = "")
fwrite(links, file.path(OUT_DIR, "08_links.csv"), na = "")
fwrite(images, file.path(OUT_DIR, "09_images.csv"), na = "")

summary <- coverage[, .(
  requested_waves = .N,
  available_waves = sum(available),
  parsed_waves = sum(parse_ok, na.rm = TRUE),
  median_days_from_target = median(days_from_target, na.rm = TRUE)
), by = .(profile_id, profile_label, category, slug, original_url)]
summary[!is.finite(median_days_from_target), median_days_from_target := NA_real_]
fwrite(summary, file.path(OUT_DIR, "10_profile_summary.csv"), na = "")

json_records <- function(x) {
  jsonlite::toJSON(
    as.data.frame(x),
    dataframe = "rows",
    auto_unbox = TRUE,
    na = "null",
    null = "null"
  )
}

message("\n>>> Building one-row-per-occupation-wave panel")
panel_rows <- list()
json_lines <- character()

if (nrow(page_meta) > 0L) {
  key_cols <- c("profile_id", "target_year", "snapshot_timestamp")
  setkeyv(tabs, key_cols)
  setkeyv(sections, key_cols)
  setkeyv(tables, key_cols)
  setkeyv(table_cells, key_cols)
  setkeyv(links, key_cols)
  setkeyv(images, key_cols)

  payload <- list(
    tabs = c("tab_id", "tab_order", "tab_label", "tab_text", "n_words"),
    sections = c(
      "tab_id", "tab_order", "tab_label", "section_order",
      "heading_level", "heading_text", "section_text", "n_words"
    ),
    links = c(
      "tab_id", "tab_order", "tab_label", "link_order", "link_text",
      "href", "normalized_href", "relation_type", "related_profile_id"
    ),
    images = c(
      "tab_id", "tab_order", "tab_label", "image_order", "src",
      "normalized_src", "alt_text", "title"
    )
  )

  for (i in seq_len(nrow(page_meta))) {
    meta <- page_meta[i]
    key <- list(meta$profile_id, meta$target_year, meta$snapshot_timestamp)
    tab_part <- tabs[key, nomatch = 0L]
    section_part <- sections[key, nomatch = 0L]
    table_part <- tables[key, nomatch = 0L]
    cell_part <- table_cells[key, nomatch = 0L]
    link_part <- links[key, nomatch = 0L]
    image_part <- images[key, nomatch = 0L]

    tab_payload <- tab_part[, payload$tabs, with = FALSE]
    section_payload <- section_part[, payload$sections, with = FALSE]
    link_payload <- link_part[, payload$links, with = FALSE]
    image_payload <- image_part[, payload$images, with = FALSE]

    table_objects <- lapply(seq_len(nrow(table_part)), function(j) {
      table_id_value <- table_part$table_id[[j]]
      list(
        table_id = table_id_value,
        tab_id = table_part$tab_id[[j]],
        tab_order = table_part$tab_order[[j]],
        tab_label = table_part$tab_label[[j]],
        table_order = table_part$table_order[[j]],
        caption = table_part$caption[[j]],
        n_rows = table_part$n_rows[[j]],
        n_cols = table_part$n_cols[[j]],
        cells = as.data.frame(
          cell_part[table_id == table_id_value, .(
            row_index, col_index, cell_text
          )]
        )
      )
    })

    related_payload <- link_payload[relation_type == "similar_occupation"]
    full_text <- paste(tab_payload$tab_text, collapse = "\n\n")
    page_version_id <- paste(
      meta$profile_id, meta$target_year, meta$snapshot_timestamp, sep = "|"
    )
    raw_md5 <- if (file.exists(meta$html_file)) {
      unname(tools::md5sum(meta$html_file))
    } else {
      NA_character_
    }

    nested <- list(
      page_version_id = page_version_id,
      profile_id = meta$profile_id,
      occupation = meta$parsed_title,
      profile_label = meta$profile_label,
      category = meta$category,
      slug = meta$slug,
      original_url = meta$original_url,
      target_year = meta$target_year,
      target_date = as.character(meta$target_date),
      snapshot_timestamp = meta$snapshot_timestamp,
      snapshot_date = as.character(meta$snapshot_date),
      days_from_target = meta$days_from_target,
      archived_url = meta$archived_url,
      last_modified = meta$last_modified,
      primary_soc_codes = meta$primary_soc_codes,
      soc_codes_in_page = meta$soc_codes_in_page,
      full_text = full_text,
      tabs = as.data.frame(tab_payload),
      sections = as.data.frame(section_payload),
      tables = table_objects,
      links = as.data.frame(link_payload),
      related_occupations = as.data.frame(related_payload),
      images = as.data.frame(image_payload),
      raw_html_file = meta$html_file,
      raw_html_md5 = raw_md5
    )

    json_lines[[length(json_lines) + 1L]] <- jsonlite::toJSON(
      nested,
      auto_unbox = TRUE,
      dataframe = "rows",
      na = "null",
      null = "null"
    )
    panel_rows[[length(panel_rows) + 1L]] <- data.table(
      page_version_id = page_version_id,
      profile_id = meta$profile_id,
      occupation = meta$parsed_title,
      profile_label = meta$profile_label,
      category = meta$category,
      slug = meta$slug,
      original_url = meta$original_url,
      target_year = meta$target_year,
      target_date = meta$target_date,
      snapshot_timestamp = meta$snapshot_timestamp,
      snapshot_date = meta$snapshot_date,
      days_from_target = meta$days_from_target,
      last_modified = meta$last_modified,
      primary_soc_codes = meta$primary_soc_codes,
      soc_codes_in_page = meta$soc_codes_in_page,
      full_text = full_text,
      tabs_json = json_records(tab_payload),
      sections_json = json_records(section_payload),
      tables_json = jsonlite::toJSON(table_objects, auto_unbox = TRUE, na = "null"),
      links_json = json_records(link_payload),
      related_occupations_json = json_records(related_payload),
      images_json = json_records(image_payload),
      raw_html_file = meta$html_file,
      raw_html_md5 = raw_md5
    )
  }
}

panel <- rbindlist(panel_rows, fill = TRUE)
fwrite(panel, file.path(OUT_DIR, "11_occupation_year_panel.csv"), na = "")
writeLines(json_lines, file.path(OUT_DIR, "11_occupation_year_panel.jsonl"), useBytes = TRUE)

relation_edges <- links[
  relation_type == "similar_occupation" &
    !is.na(related_profile_id) &
    !is.na(link_text) & nzchar(link_text),
  .(
    source_page_version_id = paste(
      profile_id, target_year, snapshot_timestamp, sep = "|"
    ),
    source_profile_id = profile_id,
    target_year,
    snapshot_timestamp,
    target_profile_id = related_profile_id,
    target_label = link_text,
    target_url = normalized_href,
    source_tab = tab_label,
    relation_type
  )
]
relation_edges <- unique(
  relation_edges,
  by = c(
    "source_page_version_id", "source_profile_id",
    "target_year", "target_profile_id"
  )
)
fwrite(
  relation_edges,
  file.path(OUT_DIR, "12_similar_occupation_edges.csv"),
  na = ""
)

if (nrow(page_meta) > 0L) {
  quality <- page_meta[, .(
    profile_id,
    profile_label,
    target_year,
    snapshot_timestamp,
    parsed_title,
    last_modified,
    primary_soc_codes,
    soc_codes_in_page
  )]
  tab_quality <- tabs[, .(
    n_tabs = uniqueN(tab_id),
    total_tab_words = sum(n_words, na.rm = TRUE),
    has_summary = any(grepl("summary", tab_label, ignore.case = TRUE)),
    has_similar_occupations = any(grepl(
      "similar occupations", tab_label, ignore.case = TRUE
    ))
  ), by = .(profile_id, target_year, snapshot_timestamp)]
  other_quality <- Reduce(
    function(x, y) merge(
      x, y,
      by = c("profile_id", "target_year", "snapshot_timestamp"),
      all = TRUE
    ),
    list(
      sections[, .(n_sections = .N), by = .(
        profile_id, target_year, snapshot_timestamp
      )],
      tables[, .(n_tables = .N), by = .(
        profile_id, target_year, snapshot_timestamp
      )],
      links[, .(
        n_links = .N,
        n_similar_occupation_links = sum(relation_type == "similar_occupation")
      ), by = .(profile_id, target_year, snapshot_timestamp)],
      images[, .(n_images = .N), by = .(
        profile_id, target_year, snapshot_timestamp
      )]
    )
  )
  quality <- merge(
    quality,
    tab_quality,
    by = c("profile_id", "target_year", "snapshot_timestamp"),
    all.x = TRUE
  )
  quality <- merge(
    quality,
    other_quality,
    by = c("profile_id", "target_year", "snapshot_timestamp"),
    all.x = TRUE
  )
  quality[, quality_ok :=
    !is.na(parsed_title) & nzchar(parsed_title) &
    n_tabs >= 1L & total_tab_words >= 80L]
} else {
  quality <- data.table()
}
fwrite(quality, file.path(OUT_DIR, "13_page_quality.csv"), na = "")

message("\n>>> OOH corpus download complete")
message("Profiles in inventory: ", nrow(profiles))
message("Profile-year pages requested: ", nrow(coverage))
message("Archived pages available: ", sum(coverage$available))
message("Pages parsed successfully: ", sum(coverage$parse_ok, na.rm = TRUE))
message("Occupation-wave panel rows: ", nrow(panel))
message("Output tables: ", OUT_DIR)

if (sum(coverage$parse_ok, na.rm = TRUE) == 0L) {
  quit(status = 2L)
}
