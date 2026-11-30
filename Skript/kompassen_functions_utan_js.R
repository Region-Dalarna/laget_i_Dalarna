# =============================================================================
# kompassen_functions_utan_js.R   (version WITHOUT any JavaScript engine)
#
# Functions for extracting data from Konsumtionskompassen
# (https://konsumtionskompassen.se), a SvelteKit-based tool from Stockholm
# Environment Institute (SEI) showing consumption-based household emissions
# for Swedish municipalities, counties, and the nation as a whole.
#
# Data is embedded in each page's <script> tag as a JavaScript literal
# (SvelteKit hydration data), not served via a separate JSON API. In this
# version the literal is read by a small parser written in R
# (kompassen_parse_js) — no JavaScript is executed and the V8 package is
# not needed. The parser fails with an error on anything it doesn't
# recognise. The result is then reshaped into tidy data frames.
#
# KEY STRUCTURAL FACTS (learned from inspecting the site's data):
#   - Every county page (e.g. /dalarna) embeds THREE things:
#       1. Sweden's national total ("sweden")
#       2. ALL 21 counties' totals ("countylist") — not just its own
#       3. Municipality-level detail ONLY for its own county ("munilist")
#   - This means one page fetch gives you national + all län totals. Only
#     municipality (kommun) detail requires fetching each relevant county's
#     own page.
#   - Swedish municipality (kommun) codes are 4 digits; the first two digits
#     are that municipality's län code. This lets us auto-derive which
#     county page(s) to fetch from a list of kommun codes.
#
# LICENSE NOTE: Konsumtionskompassen's data is licensed CC BY-NC-ND 4.0.
# Free to use for non-commercial purposes, unmodified, with attribution:
# "Stockholm Environment Institute (SEI), Konsumtionskompassen, 2025"
# See: https://konsumtionskompassen.se/om
#
# Usage:
#   source("kompassen_functions_utan_js.R")
#
#   # Sweden + Stockholms län
#   get_kompassen_data(region = c("00", "01"))
#
#   # Dalarna county + a couple of its municipalities
#   get_kompassen_data(region = c("20", "2080", "2081"))
#
#   # Just 2022, kommun level only, everywhere in Sweden (fetches all 21
#   # county pages the first time — slow, but cached for the rest of the
#   # session)
#   get_kompassen_data(level = "kommun", year = 2022)
# =============================================================================

library(rvest)
library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)

# --- Helper: null-coalescing operator -----------------------------------
`%||%` <- function(a, b) if (!is.null(a)) a else b

KOMPASSEN_BASE_URL <- "https://konsumtionskompassen.se"


# --- 0. Pure-R parser for the page's data (NO JavaScript is executed) -----
# The data on the page is a JavaScript *literal*: objects with unquoted keys,
# arrays, numbers, strings, null/true/false, and (for repeated objects) a
# small wrapper of the form
#     (function(a){ a["2019"]=5999.7; ... ; return {...} }(Object.create(null)))
# Instead of running that in a JS engine, we read it as text with a tiny
# parser that only understands exactly these constructs:
#   - tokens are found with ONE regular expression; any character that is not
#     part of a recognised token (other than whitespace) stops the parse
#   - the only "statements" allowed inside the wrapper are plain assignments
#     like  a["2019"]=<value>;  or  a.key=<value>;
#   - the only "calls" allowed are  Object.create(null)  and  void 0
# Anything else (fetch(...), eval(...), loops, operators, ...) is simply not
# understood and makes the parser stop with an error. Nothing is ever
# evaluated, so there is nothing that could run on your computer.
#
# Returns the same nested list structure as jsonlite::fromJSON(...,
# simplifyVector = FALSE) would for the equivalent JSON.
kompassen_parse_js <- function(txt) {
  tok_pat <- paste0(
    "\"(?:[^\"\\\\]|\\\\.)*\"",                       # double-quoted string
    "|-?(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?",  # number (also ".5", "-.5")
    "|[A-Za-z_$][A-Za-z0-9_$]*",                      # identifier / keyword
    "|[{}\\[\\]():,;=.]"                              # punctuation
  )
  
  # PERFORMANCE: work on BYTES (useBytes = TRUE). The text contains non-ASCII
  # characters (ä, ö), and for such UTF-8 strings R finds each substring by
  # counting characters from the START of the string. With ~100,000 tokens in
  # a ~600 kB string that makes regmatches() quadratic (minutes). Byte offsets
  # are looked up directly, so it takes about a second instead. All token
  # characters we care about are ASCII; multi-byte characters only occur
  # inside quoted strings, which the pattern treats as plain bytes.
  m       <- gregexpr(tok_pat, txt, perl = TRUE, useBytes = TRUE)
  tokens  <- regmatches(txt, m)[[1]]
  Encoding(tokens) <- "UTF-8"                        # regmatches() marks them "bytes"
  between <- regmatches(txt, m, invert = TRUE)[[1]]  # text before token k = between[k]
  n   <- length(tokens)
  pos <- 1L
  vars <- new.env(parent = emptyenv())
  
  fail <- function(msg) {
    stop("Kunde inte tolka datat (", msg, "). Sidans struktur kan ha ändrats.",
         call. = FALSE)
  }
  peek <- function(k = 0L) if (pos + k <= n) tokens[pos + k] else ""
  advance <- function() {
    if (pos > n) fail("oväntat slut på datat")
    t <- tokens[pos]
    pos <<- pos + 1L
    t
  }
  expect <- function(x) {
    t <- advance()
    if (!identical(t, x)) fail(paste0("förväntade '", x, "' men fann '", t, "'"))
    invisible(t)
  }
  empty_obj <- function() structure(list(), names = character(0))
  unquote <- function(t) {
    s <- substr(t, 2L, nchar(t) - 1L)
    if (grepl("\\", s, fixed = TRUE)) s <- jsonlite::fromJSON(t)  # rare: escapes
    s
  }
  to_number <- function(t) {
    x <- as.numeric(t)
    if (!grepl("[.eE]", t) && abs(x) < .Machine$integer.max) as.integer(x) else x
  }
  
  parse_value <- function() {
    t <- peek()
    if (t == "{") return(parse_object())
    if (t == "[") return(parse_array())
    if (t == "(") return(parse_function_call())
    if (startsWith(t, "\"")) { advance(); return(unquote(t)) }
    if (grepl("^-?(?:[0-9]|\\.[0-9])", t, perl = TRUE)) { advance(); return(to_number(t)) }
    if (t == "true")  { advance(); return(TRUE) }
    if (t == "false") { advance(); return(FALSE) }
    if (t == "null")  { advance(); return(NULL) }
    if (t %in% c("undefined", "NaN")) { advance(); return(NA) }
    if (t == "Infinity") { advance(); return(Inf) }
    if (t == "void") { advance(); parse_value(); return(NA) }
    if (t == "Array" && peek(1L) == "(") {            # Array(5): pre-sized array, filled in later
      advance(); advance()
      len <- advance()
      if (!grepl("^[0-9]+$", len)) fail("ogiltig arraylängd")
      expect(")")
      return(vector("list", as.integer(len)))         # unnamed list of NULLs
    }
    if (t == "Object" && peek(1L) == "." && peek(2L) == "create") {
      advance(); advance(); advance()
      expect("("); expect("null"); expect(")")
      return(empty_obj())
    }
    if (grepl("^[A-Za-z_$]", t) && exists(t, envir = vars, inherits = FALSE)) {
      advance()
      return(get(t, envir = vars, inherits = FALSE))
    }
    fail(paste0("oväntat element '", t, "'"))
  }
  
  parse_object <- function() {
    expect("{")
    out <- list()
    keys <- character(0)
    while (peek() != "}") {
      kt <- advance()
      key <- if (startsWith(kt, "\"")) unquote(kt) else kt
      expect(":")
      v <- parse_value()
      out[length(out) + 1L] <- list(v)
      keys <- c(keys, key)
      if (peek() == ",") advance() else if (peek() != "}") fail("saknar ',' eller '}'")
    }
    expect("}")
    names(out) <- keys
    out
  }
  
  parse_array <- function() {
    expect("[")
    out <- list()
    while (peek() != "]") {
      v <- parse_value()
      out[length(out) + 1L] <- list(v)
      if (peek() == ",") advance() else if (peek() != "]") fail("saknar ',' eller ']'")
    }
    expect("]")
    out
  }
  
  parse_args <- function() {
    args <- list()
    while (peek() != ")") {
      v <- parse_value()
      args[length(args) + 1L] <- list(v)
      if (peek() == ",") advance() else if (peek() != ")") fail("saknar ',' eller ')'")
    }
    args
  }
  
  # (function(a,b){ a["x"]=...; return <value> }(args))   or   (function(a){...})(args)
  parse_function_call <- function() {
    expect("("); expect("function"); expect("(")
    params <- character(0)
    while (peek() != ")") {
      params <- c(params, advance())
      if (peek() == ",") advance()
    }
    expect(")")
    if (peek() != "{") fail("förväntade funktionskropp")
    
    # Skip over the body first (matching braces on the token level), so the
    # arguments after it are known before the body is read.
    body_start <- pos
    depth <- 0L
    i <- pos
    repeat {
      if (i > n) fail("funktionskroppen avslutas aldrig")
      tk <- tokens[i]
      if (tk == "{") {
        depth <- depth + 1L
      } else if (tk == "}") {
        depth <- depth - 1L
        if (depth == 0L) break
      }
      i <- i + 1L
    }
    pos <<- i + 1L
    
    if (peek() == ")") {          # (function(){...})(args)
      advance(); expect("(")
      args <- parse_args()
      expect(")")
    } else {                      # (function(){...}(args))
      expect("(")
      args <- parse_args()
      expect(")"); expect(")")
    }
    if (length(args) > length(params)) fail("fler argument än parametrar")
    end_pos <- pos
    
    # Read the body with the parameters bound to their arguments
    new_vars <- new.env(parent = emptyenv())
    for (k in seq_along(params)) {
      assign(params[k], if (k <= length(args)) args[[k]] else NA, envir = new_vars)
    }
    saved <- vars
    vars <<- new_vars
    pos <<- body_start
    expect("{")
    while (peek() != "return") {
      vn <- advance()
      if (!exists(vn, envir = vars, inherits = FALSE)) fail(paste0("okänd variabel '", vn, "'"))
      if (peek() == "[") {
        advance()
        kt <- advance()
        expect("]")
        key_is_num <- !startsWith(kt, "\"")
        key <- if (key_is_num) kt else unquote(kt)
      } else if (peek() == ".") {
        advance()
        key <- advance()
        key_is_num <- FALSE
      } else {
        fail("oväntad sats i funktionskroppen")
      }
      expect("=")
      val <- parse_value()
      if (peek() == ";") advance()
      cur <- get(vn, envir = vars, inherits = FALSE)
      if (!is.list(cur)) fail(paste0("'", vn, "' är inte ett objekt eller en lista"))
      if (key_is_num && is.null(names(cur))) {
        cur[as.integer(key) + 1L] <- list(val)     # array index (0-based in JS)
      } else {
        cur[key] <- list(val)
      }
      assign(vn, cur, envir = vars)
    }
    expect("return")
    val <- parse_value()
    if (peek() == ";") advance()
    expect("}")
    vars <<- saved
    pos <<- end_pos
    val
  }
  
  result <- parse_value()
  
  # Everything that was consumed must have been recognised tokens + whitespace
  consumed <- pos - 1L
  # (useBytes = TRUE because `between` is byte-marked, see above)
  gaps <- gsub("[ \t\r\n]+", "", between[seq_len(consumed)], useBytes = TRUE)
  if (consumed < 1L || any(nzchar(gaps))) {
    fail("tecken som inte känns igen")
  }
  result
}


# --- 1. Fetch and parse a Konsumtionskompassen page ----------------------
# Fetches the page HTML, finds the <script> tag containing "kit.start",
# cuts out the data array that follows "data: [", and reads it with
# kompassen_parse_js() (no JavaScript is executed). Returns the resulting
# nested list.
get_kompassen_page <- function(url) {
  resp <- request(url) |> req_perform()
  html <- resp_body_string(resp)
  page <- read_html(html)
  
  # Pick the SvelteKit hydration script by CONTENT, not by position. The
  # site has added/reordered scripts before (cookie consent, analytics), so
  # "the first <script>" is not reliable.
  all_scripts <- html_text(page |> html_elements("script"))
  idx <- which(str_detect(all_scripts, fixed("kit.start")))
  if (length(idx) == 0) {
    stop("Hittar inget SvelteKit-datascript på ", url,
         " (inget <script> innehåller 'kit.start'). Sidans struktur kan ha ändrats.")
  }
  script1 <- all_scripts[idx[1]]
  
  m <- regexpr("data:\\s*\\[", script1, perl = TRUE)
  if (m == -1L) {
    stop("Hittade SvelteKit-scriptet på ", url,
         " men inte 'data: [...]'. Sidans struktur kan ha ändrats.")
  }
  start <- as.integer(m) + attr(m, "match.length") - 1L   # position of the "["
  data_text <- substr(script1, start, nchar(script1))
  
  kompassen_parse_js(data_text)
}


# --- 1b. Cached version -----------------------------------------------------
# Simple in-memory cache so repeated calls within the same R session don't
# re-fetch a page we already have. Cache is cleared when the session ends;
# call kompassen_clear_cache() to force a refresh sooner.
.kompassen_cache <- new.env(parent = emptyenv())

get_kompassen_page_cached <- function(url) {
  if (!is.null(.kompassen_cache[[url]])) return(.kompassen_cache[[url]])
  parsed <- get_kompassen_page(url)
  .kompassen_cache[[url]] <- parsed
  parsed
}

kompassen_clear_cache <- function() {
  rm(list = ls(envir = .kompassen_cache), envir = .kompassen_cache)
  invisible(NULL)
}


# --- 2. Extract municipality-level (kommun) yoy table ---------------------
# Uses exact (non-partial) list-name matching via names() %in% checks to
# avoid R's $ partial-matching gotcha (e.g. "county" matching "countylist").
extract_kommun_yoy <- function(parsed) {
  muni_block <- keep(parsed, ~ "munilist" %in% names(.x$data))[[1]]$data[["munilist"]]
  
  map_dfr(muni_block, function(m) {
    yoy <- m$yoy
    pop <- m$population
    
    tibble(
      niva = "kommun",
      regionkod = m$code,
      region_namn = m$name,
      year = as.integer(names(yoy)),
      kg_co2e_per_capita = unlist(yoy)
    ) |>
      left_join(
        tibble(year = as.integer(names(pop)), befolkning = unlist(pop)),
        by = "year"
      )
  })
}


# --- 3. Extract county-level (län) yoy for a SINGLE county's own page -----
# DEPRECATED as of the multi-county update: extract_lan_list_yoy() (below)
# is preferred since it gets all 21 counties from one page fetch. Kept here
# for backward compatibility / in case a single-county-page workflow is
# still useful.
extract_lan_yoy <- function(parsed, kommun_df) {
  county_block <- keep(parsed, ~ "county" %in% names(.x$data))[[1]]$data[["county"]]
  yoy <- county_block$yoy
  
  befolkning_lan <- kommun_df |>
    group_by(year) |>
    summarise(befolkning = sum(befolkning, na.rm = TRUE), .groups = "drop")
  
  tibble(
    niva = "lan",
    regionkod = county_block$code,
    region_namn = county_block$nicename %||% county_block$name,
    year = as.integer(names(yoy)),
    kg_co2e_per_capita = unlist(yoy)
  ) |>
    left_join(befolkning_lan, by = "year") |>
    relocate(befolkning, .after = region_namn)
}


# --- 4. Extract Sweden's national yoy row ----------------------------------
extract_sweden_yoy <- function(top_level_data) {
  sw <- top_level_data$sweden
  yoy <- sw$yoy
  pop <- sw$population
  
  tibble(
    niva = "land",
    regionkod = "00",
    region_namn = "Sverige",
    year = as.integer(names(yoy)),
    kg_co2e_per_capita = unlist(yoy)
  ) |>
    left_join(
      tibble(year = as.integer(names(pop)), befolkning = unlist(pop)),
      by = "year"
    )
}


# --- 5. Extract all 21 counties' yoy rows from a single page's countylist --
extract_lan_list_yoy <- function(top_level_data) {
  county_list <- top_level_data$countylist
  
  map_dfr(county_list, function(c) {
    yoy <- c$yoy
    pop <- c$population
    
    tibble(
      niva = "lan",
      regionkod = c$code,
      region_namn = c$nicename %||% c$name,
      year = as.integer(names(yoy)),
      kg_co2e_per_capita = unlist(yoy)
    ) |>
      left_join(
        tibble(year = as.integer(names(pop)), befolkning = unlist(pop)),
        by = "year"
      )
  })
}


# --- 6. Main wrapper: no URL needed, figures out what to fetch -------------
# level:  "land" (Sweden), "lan" (counties), "kommun" (municipalities), or
#         "all" (default). "both" is accepted as a deprecated synonym for
#         "all", from an earlier version of this function.
# region: "*" (default, everything) or a vector mixing "00" (Sweden),
#         2-digit län codes, 4-digit kommun codes, and/or region names
#         (e.g. c("00", "20", "2080", "2081"), or c("Falun", "Borlänge")).
#         Name-based matching is slower (see note below).
# year:   "*" (default, all years) or a vector of years, e.g. 2022 or
#         c(2021, 2022).
#
# NOTE ON PERFORMANCE: national + all 21 counties come from a single page
# fetch (cached after the first call). Municipality-level data requires
# fetching each relevant county's own page — if region codes are 4-digit
# kommun codes, only the needed county page(s) are fetched; if region is
# "*" or includes names (which can't be mapped to a county without fetching
# everything), all 21 county pages are fetched, which is slow the first
# time but cached for the rest of the session.
get_kompassen_data <- function(level = "all", region = "*", year = "*") {
  # Guard against accidentally passing `region` positionally (it would land
  # in `level`, since that's the first argument) — fail clearly instead of
  # with a cryptic "condition has length > 1" error from if(need_kommun).
  if (length(level) != 1 || !level %in% c("land", "lan", "kommun", "all", "both")) {
    stop(
      "`level` must be a single value: \"land\", \"lan\", \"kommun\", or \"all\".\n",
      "Got: ", paste(utils::head(level, 5), collapse = ", "),
      if (length(level) > 1) " ... \n" else "\n",
      "Tip: if you meant to pass region codes, use region = ... explicitly, e.g.\n",
      "  get_kompassen_data(region = region)"
    )
  }
  
  if (identical(level, "both")) level <- "all"  # backward compatibility
  
  # One fetch gives us Sweden + all 21 counties
  top_parsed <- get_kompassen_page_cached(paste0(KOMPASSEN_BASE_URL, "/dalarna"))
  top_blocks <- keep(top_parsed, ~ "countylist" %in% names(.x$data))
  if (length(top_blocks) == 0) {
    stop("Hittar inte 'countylist' i sidans data. Konsumtionskompassens ",
         "datastruktur kan ha ändrats — kontrollera get_kompassen_page().")
  }
  top_level_data <- top_blocks[[1]]$data
  
  county_lookup <- map_dfr(top_level_data$countylist, function(c) {
    tibble(slug = c$slug, code = c$code, name = c$name, nicename = c$nicename)
  })
  
  sweden_df <- extract_sweden_yoy(top_level_data)
  lan_df    <- extract_lan_list_yoy(top_level_data)
  
  # --- Figure out which county page(s) we need for municipality data ---
  need_kommun <- level %in% c("kommun", "all")
  kommun_df <- tibble()
  
  if (need_kommun) {
    if (identical(region, "*")) {
      slugs_needed <- county_lookup$slug
    } else {
      four_digit <- region[nchar(region) == 4]
      county_codes_needed <- unique(substr(four_digit, 1, 2))
      
      non_numeric <- region[!grepl("^[0-9]+$", region)]
      if (length(non_numeric) > 0) {
        # Can't derive the county from a name without fetching everything,
        # so fall back to all counties (slower, but correct)
        slugs_needed <- county_lookup$slug
        message("region includes name(s), not just codes — fetching all counties to search by name (slower). Use regionkod where possible.")
      } else {
        slugs_needed <- county_lookup$slug[county_lookup$code %in% county_codes_needed]
      }
    }
    
    kommun_df <- map_dfr(slugs_needed, function(slug) {
      url <- paste0(KOMPASSEN_BASE_URL, "/", slug)
      already_cached <- !is.null(.kompassen_cache[[url]])
      p <- get_kompassen_page_cached(url)
      if (!already_cached) Sys.sleep(0.2)  # polite pause, only on fresh fetches
      extract_kommun_yoy(p)
    })
  }
  
  result <- bind_rows(sweden_df, lan_df, kommun_df)
  
  if (!identical(level, "all")) {
    result <- result |> filter(niva == level)
  }
  
  if (!identical(region, "*")) {
    result <- result |>
      filter(regionkod %in% region |
               str_to_lower(region_namn) %in% str_to_lower(region))
  }
  
  if (!identical(year, "*")) {
    # NOTE: must use .data$year / .env$year_filter pronouns here. Without
    # them, dplyr's data masking resolves BOTH occurrences of a bare `year`
    # inside filter() against the `year` COLUMN (since the function argument
    # is also named `year`), making the condition always TRUE and silently
    # filtering nothing.
    year_filter <- if (identical(year, "9999")) {
      max(result$year, na.rm = TRUE)  # "9999" = always the latest available year
    } else {
      as.integer(year)
    }
    result <- result |> filter(.data$year %in% .env$year_filter)
  }
  
  result |> arrange(niva, region_namn, year)
}


# --- 7. Population-weighted aggregate for CUSTOM groupings ----------------
# Use this only when you need a total for an arbitrary subset of
# municipalities that isn't already provided as an official "lan" or "land"
# row (e.g. a functional region, or a hand-picked comparison group). For an
# official county or national total, just filter get_kompassen_data() on
# its regionkod instead — that's SEI's own figure, not a reconstruction.
#
# Expects a kommun-level data frame (as returned by get_kompassen_data()
# with level = "kommun" or "all") containing befolkning and
# kg_co2e_per_capita columns.
weighted_regional_total <- function(kommun_df) {
  kommun_df |>
    filter(niva == "kommun") |>
    group_by(year) |>
    summarise(
      kg_co2e_per_capita = weighted.mean(kg_co2e_per_capita, w = befolkning),
      befolkning_total = sum(befolkning),
      .groups = "drop"
    )
}