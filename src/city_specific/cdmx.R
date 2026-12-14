# ============================================================================================
# IDB: Air monitoring — Ciudad De México (CDMX) module
# ============================================================================================
#' @Goal  : CDMX-specific parameters, download/process wrappers, and any site-specific code
#' @Date   : Aug 2025
#' @Author : Marcos Paulo
# Obs: Expect the caller to have already sourced:
#   - src/config_utils_download_data.R  (selenium helpers, waits, clicking helpers, etc.)
#   - src/config_utils_process_data.R   (merge, tidy, QA, parquet writing, etc.)
#   - src/cities/registry.R
# 
# Others obs:
# Definition of the metropolitan area comes from the following document:
# Jiménez Uribe, R., et al (2023). 
# Metrópolis de México 2020. Secretaría de Desarrollo Agrario, Territorial y Urbano.
# ============================================================================================

# Package required by this module.
library(dplyr)

# Parameters (single source)

cdmx_cfg <- list(
  id               = "Mexico City",
  tz               = "America/Mexico_City",
  years            = 2000L:2023L,
  station_buffer_km = 20,
  processing_tz    = "UTC",
  dl_dir           = here::here("data", "downloads", "cdmx"),
  out_dir          = here::here("data", "interim"),
  cities_in_metro  = c(09002, 09003, 09004, 09005, 09006, 09007, 09008, 09009, 09010, 09011,
                       09012, 09013, 09014, 09015, 09016, 09017, 13013, 13069, 15002, 15011,
                       15013, 15020, 15022, 15023, 15024, 15025, 15028, 15029, 15030, 15031,
                       15033, 15035, 15037, 15038, 15039, 15044, 15046, 15053, 15057, 15058,
                       15059, 15060, 15069, 15070, 15075, 15081, 15083, 15084, 15089, 15091,
                       15092, 15093, 15095, 15099, 15100, 15103, 15104, 15108, 15109, 15120,
                       15121, 15122, 15125),
  which_states     = c("Guerrero", "Hidalgo", "México", "Michoacán", "Morelos", "Querétaro",
                       "Puebla", "Tlaxcala"),
  base_url_shp     = "https://www.inegi.org.mx/app/biblioteca/ficha.html?upc=794551132173",
  base_url_sinaica = "https://sinaica.inecc.gob.mx/scica/",
  base_url_census  = "https://www.inegi.org.mx/programas/ccpv/2020/#microdatos",
  url_loc_stations_others =
    "https://sinaica.inecc.gob.mx/index.php",
  url_loc_stations_cdmx   =
    "https://www.aire.cdmx.gob.mx/default.php?opc=%27aKBhnmI=%27&opcion=Zg==",
  # Catalog spelling -> hourly-data spelling. Netzahualcoyotl and Nezahualcoyotl are
  # two real stations 2.8 km apart, not a typo, so they are deliberately absent here.
  station_nme_map = c(
    "Mguel Hidalgo"             = "Miguel Hidalgo",
    "San Juan Aragón"           = "San Juan de Aragón",
    "Investigaciones Nucleares" = "Instituto Nacional de Investigaciones Nucleares"),

  # INEGI names -> the canonical schema of doc/data_dictionary.md. Applied by
  # apply_canonical_names() at the end of processing; see that function's @details.
  schema = list(
    geo_level    = "municipio",
    # INEGI keys lose their leading zero when read as numbers ("09002" -> 9002), and the
    # spatial layers ship the padded form, so pad here rather than at every join.
    geo_id_width = 5L,
    census_micro = c(
      CVE_MUN     = "geo_id",        # INEGI key: 2-digit state + 3-digit municipality
      FACTOR      = "person_weight", # INEGI expansion factor; a real sample weight
      escolaridad = "educ_years",
      ingtrmen    = "income_raw",    # income before winsorising
      edad        = "age"),
    census_geo   = c(
      CVE_MUN  = "geo_id",
      weight   = "pop_total",
      ingtrmen = "income_raw"),
    # INEGI's ENT/MUN are consumed when CVE_MUN is built; the schooling sources stay.
    raw          = c("NIVACAD", "ESCOLARI", "ESCOACUM"),
    stations     = c(station = "station_id"))
  )

# ============================================================================================
# CDMX-specific helpers function (most for downloading pollution data from stations)
# ============================================================================================
# ------------------------------------------------------------------------------------------
# Function: .http_retry_get_robust
#' @param url                        target URL
#' @param ua                         httr::user_agent(...) object
#' @param timeout_sec                per-attempt timeout
#' @param verbose                    print progress (TRUE/FALSE)
#' @param allow_insecure_fallback        one last attempt with verify OFF if SSL chain fails
# 
#' @return     httr response (status 200) or stop() with a helpful message
#' @Purpose   : Robust GET for Docker + OpenSSL 3:
#              - strict TLS over IPv4
#              - retry with OpenSSL security level 1 (verification ON)
#              - optional insecure try
#              - http:// fallback
# Notes      : The curl/httr option name is **ssl_cipher_list** (not 'ciphers').
#              The OpenSSL string is "DEFAULT@SECLEVEL=1".
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# ------------------------------------------------------------------------------------------
.http_retry_get_robust <- function(url, ua, timeout_sec = 30,
                                   verbose = TRUE,
                                   allow_insecure_fallback = TRUE) {
  is_sslish <- function(msg) {
    grepl("SSL|certificate|verify|peer|issuer|CA|handshake|dh key too small",
          msg, ignore.case = TRUE)
  }

  # A) Strict TLS over IPv4 (some gov hosts have flaky IPv6)
  resp <- try(
    httr::RETRY(
      "GET", url, ua,
      httr::config(ipresolve = 1),
      httr::timeout(timeout_sec),
      times = 4, pause_min = 1, pause_cap = 4, terminate_on = c(200),
      quiet = !isTRUE(verbose)
    ),
    silent = TRUE
  )
  if (!inherits(resp, "try-error") && httr::status_code(resp) == 200L) return(resp)
  
  last_msg <- if (inherits(resp, "try-error")) {
    conditionMessage(attr(resp, "condition"))
  } else {
    paste("HTTP", httr::status_code(resp))
  }
  
  # B) OpenSSL 3 policy: lower security level for this request (keep verification ON)
  if (is_sslish(last_msg)) {
    if (isTRUE(verbose)) {
      message("[warn] SSL policy error (OpenSSL 3). Retrying @SECLEVEL=1…")
    }
    resp2 <- try(
      httr::RETRY(
        "GET", url, ua,
        # IMPORTANT: use 'ssl_cipher_list' (curl option CURLOPT_SSL_CIPHER_LIST)
        httr::config(ipresolve = 1, ssl_cipher_list = "DEFAULT@SECLEVEL=1"),
        httr::timeout(timeout_sec),
        times = 3, pause_min = 1, pause_cap = 3, terminate_on = c(200),
        quiet = !isTRUE(verbose)
      ),
      silent = TRUE
    )
    if (!inherits(resp2, "try-error") && httr::status_code(resp2) == 200L) return(resp2)
    last_msg <- if (inherits(resp2, "try-error")) {
      conditionMessage(attr(resp2, "condition"))
    } else {
      paste("HTTP", httr::status_code(resp2))
    }
  }
  
  # C) Optional: single insecure try (verification OFF) as a last resort
  if (allow_insecure_fallback && is_sslish(last_msg)) {
    if (isTRUE(verbose)) {
      message("[warn] SSL chain error. Retrying once without verification…")
    }
    resp3 <- try(
      httr::RETRY(
        "GET", url, ua,
        httr::config(ipresolve = 1, ssl_verifypeer = 0L, ssl_verifyhost = 0L),
        httr::timeout(timeout_sec),
        times = 1, terminate_on = c(200), quiet = !isTRUE(verbose)
      ),
      silent = TRUE
    )
    if (!inherits(resp3, "try-error") && httr::status_code(resp3) == 200L) return(resp3)
    last_msg <- if (inherits(resp3, "try-error")) {
      conditionMessage(attr(resp3, "condition"))
    } else {
      paste("HTTP", httr::status_code(resp3))
    }
  }
  
  # D) http:// fallback (warn loudly)
  if (grepl("^https://", url, ignore.case = TRUE)) {
    url_http <- sub("^https://", "http://", url, ignore.case = TRUE)
    resp4 <- try(
      httr::RETRY(
        "GET", url_http, ua,
        httr::config(ipresolve = 1),
        httr::timeout(timeout_sec),
        times = 2, pause_min = 1, pause_cap = 2, terminate_on = c(200),
        quiet = !isTRUE(verbose)
      ),
      silent = TRUE
    )
    if (!inherits(resp4, "try-error") && httr::status_code(resp4) == 200L) {
      warning("Fell back to plain HTTP (no TLS).")
      return(resp4)
    }
    last_msg <- if (inherits(resp4, "try-error")) {
      conditionMessage(attr(resp4, "condition"))
    } else {
      paste("HTTP", httr::status_code(resp4))
    }
  }
  
  stop("HTTP/TLS error while fetching: ", url, "\nLast error: ", last_msg)
}
# ------------------------------------------------------------------------------------------
# Function: selenium_start_session_flat_first
#' @param container                    logical; TRUE when using docker-compose service
#' @param wd_request_timeout_ms        integer; per-request HTTP timeout to the driver
# 
#' @return     selenium::SeleniumSession
#' @Purpose   : Start Selenium with flat (W3C) capabilities only — avoids the
#              "Illegal key values seen in w3c capabilities" 500 error.
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# ------------------------------------------------------------------------------------------
selenium_start_session_flat_first <- function(container = TRUE,
                                              wd_request_timeout_ms = 60000L) {
  sel_host <- if (container) "selenium" else "localhost"
  sel_port <- if (container) 4444L      else 4445L
  
  flat_caps <- list(
    browserName = "firefox",
    acceptInsecureCerts = TRUE,
    "moz:firefoxOptions" = list(args = list(), prefs = list()),
    timeouts = list(implicit = 0L, pageLoad = 120000L, script = 60000L)
  )
  
  ses_args <- list(
    browser      = "firefox",
    host         = sel_host,
    port         = sel_port,
    capabilities = flat_caps
  )
  fml <- try(names(formals(selenium::SeleniumSession$new)), silent = TRUE)
  if (!inherits(fml, "try-error")) {
    if ("request_timeout" %in% fml) {
      ses_args$request_timeout <- as.integer(wd_request_timeout_ms)
    } else if ("http_timeout_ms" %in% fml) {
      ses_args$http_timeout_ms <- as.integer(wd_request_timeout_ms)
    }
  }
  do.call(selenium::SeleniumSession$new, ses_args)
}
# --------------------------------------------------------------------------------------------
# Function: sinaica_scroll_into_view_sel
#' @param session        SeleniumSession
#' @param sel            CSS selector to bring into view
# 
#' @return     invisible(TRUE)
#' @Purpose   : Scroll the first match of `sel` into view (best-effort).
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
sinaica_scroll_into_view_sel <- function(session, sel) {
  js <- paste0(
    "var s=", jsonlite::toJSON(sel, auto_unbox = TRUE), ";",
    "var e=document.querySelector(s);",
    "if(e && e.scrollIntoView){",
    "  try{e.scrollIntoView({block:'start'});}catch(_){e.scrollIntoView();}",
    "}"
  )
  try(session$execute_script(js), silent = TRUE)
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function: sinaica_wait_state_table
#' @param session         SeleniumSession
#' @param timeout         seconds to wait (default 30)
#' @param min_rows        minimal station rows required (default 1)
# 
#' @return     TRUE if table rows are present; FALSE otherwise
#' @Purpose  : After picking a state, wait until the stations table exists. The table can be
#              lazy-rendered near the bottom, so we close overlays, scroll, and re-check.
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
sinaica_wait_state_table <- function(session, timeout = 30, min_rows = 1) {
  t0 <- Sys.time()
  repeat {
    # Close any lingering dropdown/modal focus
    try(session$execute_script("try{document.activeElement.blur();}catch(_){}"),
        silent = TRUE)
    
    # Count Estación cells (what we actually need to click)
    n <- try(
      session$execute_script(
        paste(
          "var r=document.querySelectorAll(",
          "'table.table.table-striped tbody tr td.tdEst[id^=\"est_\"]');",
          "return r ? r.length : 0;"
        )
      )[[1]],
      silent = TRUE
    )
    n_ok <- !inherits(n, "try-error") && is.finite(n) &&
      suppressWarnings(as.integer(n)) >= min_rows
    if (n_ok) {
      # Bring the first table into view for reliable clicks
      sinaica_scroll_into_view_sel(
        session, "table.table.table-striped tbody tr td.tdEst[id^='est_']"
      )
      return(TRUE)
    }
    
    # Nudge page to trigger lazy rendering
    try(session$execute_script(
      "try{window.scrollBy(0, Math.max(200, window.innerHeight/2));}catch(_){}"
    ), silent = TRUE)
    
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) break
    Sys.sleep(0.35)
  }
  FALSE
}
# ------------------------------------------------------------------------------------------
# Function: sinaica_clean_text
#' @param x        character
#' @return     trimmed UTF-8 string with collapsed whitespace
#' @Purpose   : Normalize text captured from pages for stable comparisons.
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# ------------------------------------------------------------------------------------------
sinaica_clean_text <- function(x) {
  x <- iconv(x %||% "", from = "", to = "UTF-8")
  x <- gsub("\u00A0", " ", x, fixed = TRUE)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}
# ------------------------------------------------------------------------------------------
# Function: sinaica_parse_coords
#' @param txt        like "20.06 N, 99.22 O"
#' @return     c(lat=..., lon=...)
#' @Purpose   : Parse N/S/E/O coordinates to signed decimal degrees.
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# ------------------------------------------------------------------------------------------
sinaica_parse_coords <- function(txt) {
  txt <- tolower(sinaica_clean_text(txt))
  m <- regmatches(
    txt,
    regexec("(-?\\d+(?:[\\.,]\\d+)?)\\s*([ns])[^\\d-]*(-?\\d+(?:[\\.,]\\d+)?)\\s*([eow])",
            txt, perl = TRUE)
  )[[1]]
  if (length(m) < 5) return(c(lat = NA_real_, lon = NA_real_))
  lat  <- as.numeric(sub(",", ".", m[2], fixed = TRUE))
  lon  <- as.numeric(sub(",", ".", m[4], fixed = TRUE))
  if (!is.na(lat) && m[3] == "s") lat <- -abs(lat)
  if (!is.na(lon) && m[5] %in% c("o","w")) lon <- -abs(lon)
  c(lat = lat, lon = lon)
}
# ------------------------------------------------------------------------------------------
# Function: sinaica_parse_alt
#' @param txt        like "2240 msnm"
#' @return     numeric altitude (meters) or NA
#' @Purpose   : Extract altitude number from free text.
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# ------------------------------------------------------------------------------------------
sinaica_parse_alt <- function(txt) {
  x <- gsub("[^0-9\\.,-]", "", tolower(txt %||% ""))
  x <- sub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}
# --------------------------------------------------------------------------------------------
# Function: sinaica_open_state_dropdown
#' @param session         SeleniumSession
#' @param timeout         integer; max seconds to wait for items (default 10)
#' @return     TRUE if the menu is open and items are present; error on timeout
#' @Purpose  : Open the "Seleccionar estado" dropdown and wait for <p.selSMCA> items.
#' @Written_on: 13/10/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
sinaica_open_state_dropdown <- function(session, timeout = 10) {
  btn <- wait_for(
    session,
    "xpath",
    paste0(
      "//button[contains(@class,'dropdown-toggle') and ",
      "contains(normalize-space(.),'Seleccionar estado')]"
    ),
    timeout = timeout
  )
  try(btn$click(), silent = TRUE)
  
  t0 <- Sys.time()
  repeat {
    n <- try(
      session$execute_script(
        "return document.querySelectorAll('p.selSMCA').length;"
      )[[1]],
      silent = TRUE
    )
    if (!inherits(n, "try-error") && is.finite(n) && n >= 5) return(TRUE)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout)
      stop("Timed out opening the 'Seleccionar estado' dropdown.")
    Sys.sleep(0.25)
  }
}
# --------------------------------------------------------------------------------------------
# Function: sinaica_select_state
#' @param session            SeleniumSession
#' @param state_name         visible text ("Hidalgo", "México", …)
#' @return     TRUE if clicked; FALSE otherwise
#' @Purpose   : Click a state row inside the dropdown (accent/space-insensitive; robust).
#' @Written_on: 14/09/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
sinaica_select_state <- function(session, state_name) {
  js <- paste0(
    "var want=", jsonlite::toJSON(state_name, auto_unbox = TRUE), ";",
    "if(Array.isArray(want)) want = want[0];",
    "if(want==null) return false;",
    # normalize input: trim, collapse spaces, remove diacritics, lowercase
    "function norm(s){",
    "s=(s||'').toString().normalize('NFD')",
    ".replace(/\\p{Diacritic}/gu,'');",
    "s=s.replace(/\\s+/g,' ').trim().toLowerCase();",
    "return s;",
    "}",
    "want = norm(want);",
    # best-effort: ensure menu is open
    "(function(){",
    "var b=document.querySelector(",
    "\"button.dropdown-toggle.btn-verde-index\"",
    ");",
    "if(b){ try{b.click();}catch(_){}}",
    "})();",
    # search across all duplicated containers
    "var opts=[].slice.call(document.querySelectorAll('p.selSMCA'));",
    "function findBy(pred){",
    "for(var i=0;i<opts.length;i++){",
    "var t=norm(opts[i].textContent);",
    "if(pred(t)){ return opts[i]; }",
    "}",
    "return null;",
    "}",
    "var el = findBy(function(t){ return t===want; });",
    "if(!el) el = findBy(function(t){ return t.startsWith(want); });",
    "if(!el) el = findBy(function(t){ return t.indexOf(want)!==-1; });",
    "if(!el) return false;",
    "try{el.scrollIntoView({block:'center'});}catch(_){ }",
    "try{el.click(); return true;}catch(_){ return false; }"
  )
  isTRUE(session$execute_script(js)[[1]])
}
# ------------------------------------------------------------------------------------------
# Function: sinaica_read_state_table
#' @param session        SeleniumSession
#' @return     data.frame(est_id, station, red)
#' @Purpose   : Read the “Red / Estación” table into a compact data frame.
# ------------------------------------------------------------------------------------------
sinaica_read_state_table <- function(session) {
  js <- "
    var rows=[].slice.call(document.querySelectorAll(
      'table.table.table-striped tbody tr'
    ));
    var out=[];
    for(var i=0;i<rows.length;i++){
      var tdR=rows[i].querySelector('td.tdRed');
      var tdE=rows[i].querySelector('td.tdEst[id^=\"est_\"]');
      if(tdR && tdE){
        out.push([tdE.id.replace('est_',''), tdE.textContent.trim(),
                  tdR.textContent.trim()]);
      }
    }
    return JSON.stringify(out);
  "
  raw <- session$execute_script(js)[[1]]
  arr <- try(jsonlite::fromJSON(raw), silent = TRUE)
  if (inherits(arr, "try-error") || !length(arr)) {
    return(data.frame(est_id=character(0), station=character(0), red=character(0)))
  }
  df <- as.data.frame(arr, stringsAsFactors = FALSE)
  names(df) <- c("est_id","station","red")
  df
}
# ------------------------------------------------------------------------------------------
# Function: sinaica_read_station_detail
#' @param session        SeleniumSession
#' @return     list with elements kv (named list), url (string), h3 (string)
#' @Purpose   : Pull key/value rows, current URL, and the <h3> title from a station page.
#' @Notes     : 
# - Restrict to 'table.tbl-est' (ignores the "Red/Estación" list table).
# - Normalize keys: trim, collapse spaces, remove diacritics, lowercase,
#   strip trailing colons. Return JSON to avoid Selenium's object coercion.
# ------------------------------------------------------------------------------------------
sinaica_read_station_detail <- function(session) {
  js <- paste(
    "function norm(s){",
    "  s=(s||'').toString().normalize('NFD')",
    "     .replace(/\\p{Diacritic}/gu,'');",
    "  s=s.replace(/\\s+/g,' ').replace(/[:\\s]+$/,'').trim().toLowerCase();",
    "  return s;",
    "}",
    "var rows=[].slice.call(",
    "  document.querySelectorAll('table.tbl-est tbody tr')",
    ");",
    "var out=[];",
    "for(var i=0;i<rows.length;i++){",
    "  var th=rows[i].querySelector('th');",
    "  var td=rows[i].querySelector('td');",
    "  if(!th||!td) continue;",
    "  var k=norm(th.textContent||'');",
    "  var v=(td.textContent||'').replace(/\\s+/g,' ').trim();",
    "  if(k){ out.push([k, v]); }",
    "}",
    "return JSON.stringify(out);",
    sep = "\n"
  )
  raw_pairs <- session$execute_script(js)[[1]]
  pairs <- try(jsonlite::fromJSON(raw_pairs), silent = TRUE)
  
  # Build named list 'kv' even if duplicates or empty.
  kv <- list()
  if (!inherits(pairs, "try-error") && length(pairs)) {
    # 'pairs' is a 2-col matrix/data.frame: [,1]=key, [,2]=value
    ks <- as.character(pairs[, 1])
    vs <- as.character(pairs[, 2])
    for (i in seq_along(ks)) kv[[ks[i]]] <- vs[i]
  }
  
  url <- session$execute_script("return location.href")[[1]]
  h3  <- session$execute_script(
    "var h=document.querySelector('h3'); return h?(h.textContent||''):'';"
  )[[1]]
  
  list(kv = kv, url = url, h3 = h3)
}
# ------------------------------------------------------------------------------------------
# Function: sinaica_wait_station_detail
#' @param session        SeleniumSession
#' @param timeout        integer; max seconds to wait for items (default 25)
#' @return     FALSE
#' @Purpose   : Stronger wait for the station detail panel
# - Waits for the specific details table to be present and visible.
# - Also checks that at least one of 'coordenadas' or 'altitud' exists.
# ------------------------------------------------------------------------------------------
sinaica_wait_station_detail <- function(session, timeout = 25) {
  t0 <- Sys.time()
  repeat {
    ok_tbl <- try(
      session$execute_script(
        paste(
          "var t=document.querySelector('table.tbl-est');",
          "if(!t) return false;",
          "var s=window.getComputedStyle(t);",
          "return s && s.display!=='none' && s.visibility!=='hidden';"
        )
      )[[1]],
      silent = TRUE
    )
    if (!inherits(ok_tbl, "try-error") && isTRUE(ok_tbl)) {
      # Peek keys quickly to ensure meaningful rows are there
      js_has <- paste(
        "function has(k){",
        "  var rows=document.querySelectorAll('table.tbl-est tbody tr');",
        "  for(var i=0;i<rows.length;i++){",
        "    var th=rows[i].querySelector('th');",
        "    if(!th) continue;",
        "    var s=(th.textContent||'').toString().normalize('NFD')",
        "      .replace(/\\p{Diacritic}/gu,'').toLowerCase();",
        "    s=s.replace(/\\s+/g,' ').replace(/[:\\s]+$/,'').trim();",
        "    if(s===k) return true;",
        "  }",
        "  return false;",
        "}",
        "return has('coordenadas') || has('altitud');",
        sep = "\n"
      )
      has_any <- try(session$execute_script(js_has)[[1]], silent = TRUE)
      if (!inherits(has_any, "try-error") && isTRUE(has_any)) return(TRUE)
    }
    
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) break
    Sys.sleep(0.25)
  }
  FALSE
}
# ------------------------------------------------------------------------------------------
# Function: sinaica_extract_name_code_from_h3
#' @param h3_txt        e.g., "Estación: Centro de Salud (ATI)"
#' @return     list(name=<station name>, code=<3–6 letters> or NA)
#' @Purpose   : Extract final station display name and CODE from the title.
# ------------------------------------------------------------------------------------------
sinaica_extract_name_code_from_h3 <- function(h3_txt) {
  x <- sinaica_clean_text(h3_txt)
  m <- regmatches(
    x, regexec("(?i)estaci[oó]n:\\s*(.+?)\\s*\\((\\w{2,6})\\)", x, perl = TRUE)
  )[[1]]
  if (length(m) >= 3) {
    return(list(name = sinaica_clean_text(m[2]), code = toupper(sinaica_clean_text(m[3]))))
  }
  list(name = NA_character_, code = NA_character_)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_slugify
#' @param x      character; any label to convert to a safe file-friendly slug
#' @return   slug (lowercase, ASCII, underscores, no dup underscores)
#' @Purpose : Build safe filenames from SMCA/red/param names.
# --------------------------------------------------------------------------------------------
sinaica_slugify <- function(x) {
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT")
  x <- tolower(gsub("[^a-zA-Z0-9]+", "_", x))
  x <- gsub("^_+|_+$", "", x)
  gsub("_+", "_", x)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_next_nonconflicting
#' @param path      full path to a file that may already exist
#' @return   path itself if free, otherwise "name_02.ext", "name_03.ext", ...
#' @Purpose : Prevent accidental overwrites on repeated downloads.
# --------------------------------------------------------------------------------------------
sinaica_next_nonconflicting <- function(path) {
  if (!file.exists(path)) return(path)
  base <- tools::file_path_sans_ext(basename(path))
  ext  <- tools::file_ext(path)
  dirn <- dirname(path)
  k <- 2L
  repeat {
    cand <- file.path(dirn, sprintf("%s_%02d.%s", base, k, ext))
    if (!file.exists(cand)) return(cand)
    k <- k + 1L
  }
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_open_descargas
#' @param session           SeleniumSession
#' @param base_url          SINAICA base
#' @param timeout_page      seconds to wait for on-load readiness
#' @param timeout_ctrl      seconds to wait for the Descargas tab controls
#' @return   TRUE (or error)
#' @Purpose : Navigate to page and activate the "Descargas" tab.
# Note     : Relies on your existing wait_ready() and wait_for() utilities.
# --------------------------------------------------------------------------------------------
sinaica_open_descargas <- function(session, base_url, timeout_page, timeout_ctrl) {
  session$navigate(base_url)
  wait_ready(session, timeout_page)
  ok_tab <- FALSE
  tab_try <- try(wait_for(session, "css selector", "#ui-id-3", timeout_ctrl),
                 silent = TRUE)
  if (!inherits(tab_try, "try-error")) { tab_try$click(); ok_tab <- TRUE } else {
    ok_tab <- sinaica_js_click_text(
      session,
      "//a[@href='#descargas' and normalize-space(.)='Descargas']"
    )
  }
  if (!ok_tab) stop("Could not activate 'Descargas' tab.")
  wait_for(session, "css selector", "#SMCASelDesc", timeout_ctrl)
  TRUE
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_js_set_select
#' @param session      SeleniumSession
#' @param id           select id
#' @param value        exact option value to set (preferred)
#' @param text         fallback exact visible text to match
#' @return   "ok" | "not-found" | "no-sel"
#' @Purpose : Robustly set a <select> value and fire change event.
# --------------------------------------------------------------------------------------------
sinaica_js_set_select <- function(session, id, value = NULL, text = NULL) {
  val <- if (is.null(value)) "null" else sprintf("'%s'", value)
  txt <- if (is.null(text))  "null" else jsonlite::toJSON(text)
  script <- paste(
    "var sel=document.getElementById('", id, "');",
    "if(!sel) return 'no-sel'; var i=-1;",
    "if(", val, "!==null){",
    " for(var k=0;k<sel.options.length;k++){",
    "  if(sel.options[k].value===", val, "){i=k;break;}",
    " }",
    "} else if(", txt, "!==null){",
    " var want=", txt, ";",
    " for(var k=0;k<sel.options.length;k++){",
    "  if(sel.options[k].text.trim()===want.trim()){i=k;break;}",
    " }",
    "}",
    "if(i<0) return 'not-found';",
    "sel.selectedIndex=i;",
    "sel.dispatchEvent(new Event('input',{bubbles:true}));",
    "sel.dispatchEvent(new Event('change',{bubbles:true}));",
    "sel.scrollIntoView({block:'center'});",
    "return 'ok';",
    sep = ""
  )
  session$execute_script(script)[[1]]
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_js_click_text
#' @param session      SeleniumSession
#' @param xpath        xpath expression to locate element
#' @return   TRUE if clicked; FALSE otherwise
#' @Purpose : Click an element found by XPath (scrolls into view first).
# --------------------------------------------------------------------------------------------
sinaica_js_click_text <- function(session, xpath) {
  sc <- sprintf(
    "var x=document.evaluate(%s,document,null," %s%
      "XPathResult.FIRST_ORDERED_NODE_TYPE,null);",
    jsonlite::toJSON(xpath), ""
  )
  sc <- paste0(
    sc,
    "var el=x.singleNodeValue; if(!el) return false;",
    "el.scrollIntoView({block:'center'}); el.click(); return true;"
  )
  isTRUE(session$execute_script(sc)[[1]])
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_read_select_df_by_id
#' @param session      SeleniumSession
#' @param id           select id
#' @return   data.frame(text, value)
#' @Purpose : Read <select> options (skip the dashed placeholder).
# --------------------------------------------------------------------------------------------
sinaica_read_select_df_by_id <- function(session, id) {
  js <- paste0(
    "var s=document.getElementById('", id, "');",
    "if(!s){return '[]';} var out=[];",
    "for(var i=0;i<s.options.length;i++){",
    " var t=s.options[i].text; var v=s.options[i].value;",
    " if(v && t && t.indexOf('- - -')===-1){ out.push([t,v]); }",
    "}",
    "return JSON.stringify(out);"
  )
  raw <- session$execute_script(js)
  if (is.list(raw)) raw <- raw[[1]]
  if (is.null(raw) || identical(raw, "")) {
    return(data.frame(text = character(0), value = character(0)))
  }
  arr <- jsonlite::fromJSON(raw)
  if (!length(arr)) return(data.frame(text = character(0), value = character(0)))
  df <- as.data.frame(arr, stringsAsFactors = FALSE)
  names(df) <- c("text","value")
  df
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_wait_options
#' @param session      SeleniumSession
#' @param id           select id
#' @param min_n        minimum options needed (excludes placeholder)
#' @param timeout      seconds to wait
#' @return   data.frame(text, value)
#' @Purpose : Wait until a <select> has at least min_n options, then return them.
# --------------------------------------------------------------------------------------------
sinaica_wait_options <- function(session, id, min_n = 1, timeout = 20) {
  t0 <- Sys.time()
  repeat {
    js_n <- paste0(
      "var s=document.getElementById('", id, "');",
      "if(!s) return 0;",
      "var n=s.options.length;",
      "if(n>0 && s.options[0].value==='') n--;",
      "return n;"
    )
    n <- session$execute_script(js_n)[[1]]
    n <- suppressWarnings(as.integer(n %||% 0L))
    if (n >= min_n) break
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) break
    Sys.sleep(1.0)
  }
  sinaica_read_select_df_by_id(session, id)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_wait_years_ready
#' @param session       SeleniumSession
#' @param par_val       value selected in parámetro <select>
#' @param timeout       seconds to wait for the year list to appear
#' @param poke_every      re-select parámetro every k tries
#' @return   data.frame(text, value) of years (possibly empty)
#' @Purpose : Wait until "Elige un año:" is populated; gently poke parámetro if stuck.
# --------------------------------------------------------------------------------------------
sinaica_wait_years_ready <- function(session, par_val,
                                     timeout = 180, poke_every = 8) {
  t0 <- Sys.time(); tries <- 0L
  repeat {
    years_df <- sinaica_wait_options(session, "yInitDesc", min_n = 1, timeout = 2)
    if (nrow(years_df)) return(years_df)
    tries <- tries + 1L
    if (tries %% poke_every == 0L) {
      sinaica_js_set_select(session, "paramSelDesc", value = par_val)
      Sys.sleep(0.8)
    }
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) {
      return(data.frame(text = character(0), value = character(0)))
    }
    Sys.sleep(0.8)
  }
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_click_el
#' @param session          SeleniumSession
#' @param el               element to click
#' @return   TRUE or error on timeout
#' @Purpose : Tries a native click. It doesn't work, make a click in a real object
# --------------------------------------------------------------------------------------------
sinaica_click_el <- function(session, el) {
  # Tries native click, then JS click using the real element object.
  ok <- try(el$click(), silent = TRUE)
  if (!inherits(ok, "try-error")) return(invisible(TRUE))
  session$execute_script(
    "var e = arguments[0];
     if (e && e.scrollIntoView) e.scrollIntoView({block:'center'});
     if (e && e.click) e.click();",
    list(el)  # IMPORTANT: pass the element, NOT el$elementId
  )
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_get_select_value
#' @param session      SeleniumSession
#' @param id           select id
#' @return   list(value, text) for the current selection (or NULLs)
#' @Purpose : Read back which option is selected now.
# --------------------------------------------------------------------------------------------
sinaica_get_select_value <- function(session, id) {
  sc <- paste0(
    "var s=document.getElementById('", id, "');",
    "if(!s) return JSON.stringify({value:null,text:null});",
    "var i=s.selectedIndex; if(i<0) i=0;",
    "var v=s.options[i] ? s.options[i].value : null;",
    "var t=s.options[i] ? s.options[i].text  : null;",
    "return JSON.stringify({value:v,text:t});"
  )
  out <- session$execute_script(sc)[[1]]
  jsonlite::fromJSON(out)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_force_select_value
#' @param session      SeleniumSession
#' @param id           select id
#' @param value        target value (string)
#' @return   "ok" | "not-found" | "no-sel"
#' @Purpose : If target is already selected, flip to a different option first to
#            ensure the change event fires, then set back to target.
# --------------------------------------------------------------------------------------------
sinaica_force_select_value <- function(session, id, value) {
  js <- paste0(
    "var s = document.getElementById('", id, "');",
    "if (!s) return 'no-sel';",
    # // ensure enabled
    "try { s.disabled = false; } catch(e) {}",
    "function fire(el){",
    "  el.dispatchEvent(new Event('input',{bubbles:true}));",
    "  el.dispatchEvent(new Event('change',{bubbles:true}));",
    "}",
    # // pick an alternate option first to guarantee a real change event
    "var target = '", value, "';",
    "var cur = s.value || null;",
    "if (cur === target) {",
    "  for (var k=0;k<s.options.length;k++){",
    "    var v=s.options[k].value;",
    "    if (v && v !== target){ s.selectedIndex=k; fire(s); break; }",
    "  }",
    "}",
    # // now set the real target
    "var ok = false;",
    "for (var k=0;k<s.options.length;k++){",
    "  if (s.options[k].value === target){ s.selectedIndex=k; fire(s); ok=true; break; }",
    "}",
    "return ok ? 'ok' : 'not-found';"
  )
  session$execute_script(js)[[1]]
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_set_year_robust
#' @param session       SeleniumSession
#' @param yr            numeric/integer year to select
#' @param par_val       parámetro value (used when re-poking the list)
#' @param timeout_year_ready      seconds to wait for the year list to load
#' @return   TRUE (or error)
#' @Purpose : Reliable "Elige un año:" selection with verification.
# --------------------------------------------------------------------------------------------
sinaica_set_year_robust <- function(session, yr, par_val, timeout_year_ready = 180) {
  years_df <- sinaica_wait_years_ready(
    session, par_val, timeout = timeout_year_ready
  )
  if (!nrow(years_df)) stop("Year list did not populate.")
  yr_chr <- as.character(yr)
  if (!any(years_df$value == yr_chr)) {
    stop("Target year ", yr_chr, " not listed for this parámetro/red/SMCA.")
  }
  # main attempt
  res <- sinaica_force_select_value(session, "yInitDesc", yr_chr)
  if (!identical(res, "ok")) {
    # as a fallback, click the <option> node and then fire change on the select
    ok <- sinaica_js_click_text(
      session, sprintf("//select[@id='yInitDesc']/option[@value='%s']", yr_chr)
    )
    if (isTRUE(ok)) {
      session$execute_script(
        "var s=document.getElementById('yInitDesc');
         if(s){
           s.dispatchEvent(new Event('input',{bubbles:true}));
           s.dispatchEvent(new Event('change',{bubbles:true}));
         }"
      )
    } else {
      stop("Could not set year (neither force nor option click worked): ", yr_chr)
    }
  }
  # verify it stuck
  sel <- sinaica_get_select_value(session, "yInitDesc")
  if (!identical(sel$value, yr_chr)) {
    stop("Year did not stick (wanted ", yr_chr, ", got ", sel$value %||% "NULL", ").")
  }
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_find_btns
#' @param session      SeleniumSession
#' @return   list(buscar = el, csv = el or NULL)
#' @Purpose : Locate "Buscar" button and any visible CSV download button(s).
# --------------------------------------------------------------------------------------------
sinaica_find_btns <- function(session) {
  # Buscar: try id first, then generic <input value="Buscar">, both guarded.
  buscar <- NULL
  e1 <- try(session$find_element("css selector", "#buscIndDesc"), silent = TRUE)
  if (!inherits(e1, "try-error")) buscar <- e1 else {
    e2 <- try(
      session$find_element(
        "xpath",
        paste0("//input[( @type='button' or @type='submit') and ",
               "normalize-space(@value)='Buscar']")
      ),
      silent = TRUE
    )
    if (!inherits(e2, "try-error")) buscar <- e2
  }
  
  # CSV candidates (same as before)
  csv_candidates <- list(
    try(session$find_element("css selector", "#descargarDesc_CSV"), silent = TRUE),
    try(session$find_element("css selector", "#btnCSV"),            silent = TRUE),
    try(session$find_element("xpath",
                             "//a[contains(normalize-space(.),'CSV')]"),
        silent = TRUE),
    try(session$find_element("xpath",
                             "//button[contains(normalize-space(.),'CSV')]"),
        silent = TRUE)
  )
  csv <- NULL
  for (e in csv_candidates) if (!inherits(e, "try-error")) { csv <- e; break }
  
  # Best-effort href (optional)
  csv_href <- NULL
  if (!is.null(csv)) {
    csv_href <- try(
      session$execute_script(
        "return arguments[0] && arguments[0].getAttribute
         ? arguments[0].getAttribute('href') : null;", list(csv)
      )[[1]],
      silent = TRUE
    )
    if (inherits(csv_href, "try-error")) csv_href <- NULL
  }
  
  list(buscar = buscar, csv = csv, href = csv_href)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_accept_modal_if_any
#' @param session      SeleniumSession
#' @return   TRUE
#' @Purpose : Click the "Aceptar" modal button if it is present right now.
# --------------------------------------------------------------------------------------------
sinaica_accept_modal_if_any <- function(session) {
  try({
    b <- session$find_element("css selector", "#btnMDAceptar")
    if (!inherits(b, "try-error")) {
      try(b$click(), silent = TRUE)
      if (inherits(try(b$click(), silent = TRUE), "try-error")) {
        session$execute_script(
          "var x=document.querySelector('#btnMDAceptar'); if(x){x.click();}"
        )
      }
      Sys.sleep(0.6)
    }
  }, silent = TRUE)
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_wait_results_or_modal
#' @param session      SeleniumSession
#' @param timeout      seconds to wait for CSV controls after Buscar
#' @return   WebElement of the CSV button (or error on timeout)
#' @Purpose : Wait for results; auto-accept modal if it appears.
# --------------------------------------------------------------------------------------------
sinaica_wait_results_or_modal <- function(session, timeout = 5) {
  t0 <- Sys.time()
  repeat {
    sinaica_accept_modal_if_any(session)
    btns <- sinaica_find_btns(session)
    if (!is.null(btns$csv)) return(btns$csv)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) {
      stop("Timeout waiting for results (CSV).")
    }
    Sys.sleep(0.5)
  }
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_wait_csv_or_nodata
#' @param session       SeleniumSession
#' @param timeout       seconds to wait overall (modal or CSV)
#' @return   list(type = "csv"/"nodata", btn = <WebElement or NULL>)
#' @Purpose : After "Buscar", wait until either the CSV button is visible or a definitive
#            "No hay datos" modal shows up. Uses only selector-based JS (no :visible, no
#            element handles passed into JS) to avoid stale-element and style() errors.
# --------------------------------------------------------------------------------------------
sinaica_wait_csv_or_nodata <- function(session, timeout = 30) {
  t0 <- Sys.time()
  
  # --- tiny utilities (selector-based; robust in headless/remote) -------------------------
  
  js_is_visible <- function(sel) {
    out <- try({
      session$execute_script(
        "var sel=arguments[0];
         var e=document.querySelector(sel);
         if(!e) return false;
         var s=window.getComputedStyle(e);
         if(!s) return false;
         var r=e.getBoundingClientRect();
         return s.display!=='none' && s.visibility!=='hidden' &&
                s.opacity!=='0' && r.width>0 && r.height>0;", list(sel)
      )[[1]]
    }, silent = TRUE)
    isTRUE(out)
  }
  
  js_click_if_visible <- function(sel) {
    ok <- try({
      session$execute_script(
        "var sel=arguments[0];
         var e=document.querySelector(sel);
         if(!e) return false;
         var s=window.getComputedStyle(e);
         if(!s) return false;
         var r=e.getBoundingClientRect();
         var vis = s.display!=='none' && s.visibility!=='hidden' &&
                   s.opacity!=='0' && r.width>0 && r.height>0;
         if(!vis) return false;
         try{ if(e.scrollIntoView) e.scrollIntoView({block:'center'}); }catch(_){}
         try{ e.click(); return true; }catch(_){}
         return false;", list(sel)
      )[[1]]
    }, silent = TRUE)
    isTRUE(ok)
  }
  
  js_modal_text_near <- function(trigger_sel) {
    out <- try({
      session$execute_script(
        "var sel=arguments[0];
         var b=document.querySelector(sel);
         if(!b) return '';
         var root=b.closest('.modal,.ui-dialog,.ui-widget,.modal-dialog')||b;
         var t=(root && root.textContent) ? root.textContent : '';
         return t;", list(trigger_sel)
      )[[1]]
    }, silent = TRUE)
    tolower(paste(out %||% "", collapse = " "))
  }
  
  # CSV candidates we accept as “results ready”
  csv_sels <- c("#descargarDesc_CSV", "#btnCSV",
                "a:contains('CSV')", "button:contains('CSV')")
  # Note: the :contains() is not real CSS. We’ll handle the text search via XPath below.
  
  # --- main wait loop ---------------------------------------------------------------------
  
  repeat {
    # 1) Long-wait modal → click “Aceptar” (may appear before any data/no-data state)
    if (js_is_visible("#btnMDAceptar")) {
      js_click_if_visible("#btnMDAceptar")
      Sys.sleep(0.25)  # small settle, then loop again
    }
    
    # 2) “No hay datos” modal → click and return fast
    if (js_is_visible("#envOkModal")) {
      txt <- js_modal_text_near("#envOkModal")
      if (grepl("\\bno\\s*hay\\s*datos\\b|\\bsin\\s*datos\\b", txt, perl = TRUE)) {
        js_click_if_visible("#envOkModal")
        Sys.sleep(0.2)
        return(list(type = "nodata", btn = NULL))
      } else {
        # some other alert → accept and continue
        js_click_if_visible("#envOkModal")
        Sys.sleep(0.2)
      }
    }
    
    # 3) CSV button present? Try strict IDs first (fast path)
    if (js_is_visible("#descargarDesc_CSV") || js_is_visible("#btnCSV")) {
      # Return a *real* WebElement for the caller
      btn <- try(session$find_element("css selector", "#descargarDesc_CSV"),
                 silent = TRUE)
      if (inherits(btn, "try-error"))
        btn <- try(session$find_element("css selector", "#btnCSV"),
                   silent = TRUE)
      if (!inherits(btn, "try-error")) return(list(type = "csv", btn = btn))
    }
    
    # 4) Fallback: look for any visible element containing “CSV” text
    #    (use XPath contains(text()) to avoid jQuery-only selectors)
    #    Try <a> and <button>.
    btn <- try(session$find_element(
      "xpath", "//a[contains(normalize-space(.),'CSV') or contains(@id,'CSV')]"
    ), silent = TRUE)
    if (inherits(btn, "try-error")) {
      btn <- try(session$find_element(
        "xpath", "//button[contains(normalize-space(.),'CSV') or contains(@id,'CSV')]"
      ), silent = TRUE)
    }
    if (!inherits(btn, "try-error")) {
      # We can’t check visibility in JS with this element (stale risk). Instead, click
      # via Selenium (will no-op if hidden), and if it’s truly there, next stage will
      # observe the download. If you prefer, you can attempt a quick JS visibility
      # check by re-querying with a selector rather than passing the element.
      return(list(type = "csv", btn = btn))
    }
    
    # 5) Timeout guard
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) {
      stop("Timeout waiting for CSV or a definitive 'No hay datos' alert.")
    }
    Sys.sleep(0.35)
  }
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_quick_csv_download
#' @param session          SeleniumSession
#' @param downloads_root      path to watch for new .csv
#' @param before           vector of files that existed before
#' @param settle_sec       small pause before clicking CSV (default 2s)
#' @param timeout_dl       seconds to wait for the actual download
#' @return   path to the downloaded file, or NULL if not available quickly
#' @Purpose : If a retry left results visible, finish immediately without full
#            re-hydration. Non-blocking probe with a short wait budget.
# --------------------------------------------------------------------------------------------
sinaica_quick_csv_download <- function(session, downloads_root, before,
                                       settle_sec = 1.0,
                                       timeout_dl_quick = 25) {
  btns <- sinaica_find_btns(session)
  if (is.null(btns$csv)) return(NULL)
  
  if (settle_sec > 0) Sys.sleep(settle_sec)
  sinaica_download_via_btn(session, btns$csv)
  
  # SHORT wait only; do not burn the whole attempt here.
  src <- try(
    wait_for_new_download(
      dir       = downloads_root,
      before    = before,
      pattern   = "\\.csv$",
      quiet_sec = 2,
      timeout   = timeout_dl_quick
    ),
    silent = TRUE
  )
  if (inherits(src, "try-error")) return(NULL)
  src
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_rehydrate_form
#' @param session             SeleniumSession
#' @param base_url            SINAICA base
#' @param smca                list(value, text) for the SMCA select
#' @param red_val             selected red value (may be "")
#' @param par_val             parámetro value
#' @param timeout_page        seconds for page ready
#' @param timeout_ctrl        seconds for controls visible
#' @param timeout_est         seconds for stations list to populate
#' @param long_pause          if TRUE add a long settle pause at the end
#' @return   TRUE if stations exist and parámetro set; FALSE if no stations
#' @Purpose : Open Descargas, set SMCA/red, add all stations, set parámetro.
# --------------------------------------------------------------------------------------------
sinaica_rehydrate_form <- function(session, base_url,
                                   smca, red_val, par_val,
                                   timeout_page, timeout_ctrl, timeout_est,
                                   long_pause = TRUE) {
  sinaica_open_descargas(session, base_url, timeout_page, timeout_ctrl)
  res <- sinaica_js_set_select(session, "SMCASelDesc",
                               value = smca$value, text = smca$text)
  if (!identical(res, "ok")) stop("SMCA select failed after reload.")
  if (nzchar(red_val)) {
    res <- sinaica_js_set_select(session, "redSelDesc", value = red_val)
    if (!identical(res, "ok")) stop("Red select failed after reload.")
  }
  wait_for(session, "css selector", "#estSelDesc", timeout_ctrl)
  st_df <- sinaica_wait_options(session, "estSelDesc", min_n = 1,
                                timeout = timeout_est)
  if (!nrow(st_df)) {
    message("      [skip] No stations in this red — skipping.")
    return(FALSE)
  }
  try(session$find_element("css selector", "#delLstEstDat")$click(),
      silent = TRUE)
  wait_for(session, "css selector", "#addTodasEstDesc", timeout_ctrl)$click()
  res <- sinaica_js_set_select(session, "paramSelDesc", value = par_val)
  if (!identical(res, "ok")) {
    ok <- sinaica_js_click_text(
      session,
      paste0("//th[normalize-space()='Selecciona un parámetro:']",
             "/following::select[1]/option[@value=",
             jsonlite::toJSON(par_val), "]")
    )
    if (!ok) stop("Failed to select parámetro after reload.")
  }
  if (isTRUE(long_pause)) Sys.sleep(45) else Sys.sleep(1.0)
  TRUE
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_download_via_btn
#' @param session              SeleniumSession
#' @param btn              Button to click on the url
#' @return   TRUE if succeeded - None otherwise
#' @Purpose : Download data through the href if present; otherwise click the element.
# --------------------------------------------------------------------------------------------
sinaica_download_via_btn <- function(session, btn) {
  href <- NULL
  try({
    href <- session$execute_script(
      paste0("return arguments[0] && arguments[0].getAttribute",
             " ? arguments[0].getAttribute('href') : null;"),
      list(btn)
    )[[1]]
  }, silent = TRUE)
  
  if (is.character(href) && nzchar(href)) {
    # Direct navigation triggers the file immediately if server sends Content-Disposition.
    session$navigate(href)
  } else {
    # Fall back to a robust click on the real element object.
    sinaica_click_el(session, btn)
  }
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_download_with_reclick
#' @param session             SeleniumSession
#' @param downloads_root      directory we are watching for the CSV
#' @param before              vector of files that existed before clicking
#' @param timeout_total       hard cap in seconds (e.g., 60–90)
#' @param click_every         seconds between retries
#' @return   path to the downloaded file (string)
#' @Purpose : Keep (re)clicking the CSV button until a new file appears, or time out.
# --------------------------------------------------------------------------------------------
sinaica_download_with_reclick <- function(session, downloads_root, before,
                                          timeout_total = 75, click_every = 4) {
  t_end <- Sys.time() + timeout_total
  attempt <- 0L
  repeat {
    attempt <- attempt + 1L
    # (Re)locate the CSV button each attempt to avoid stale references
    btns <- sinaica_find_btns(session)
    if (is.null(btns$csv)) {
      # sometimes the modal is back—accept if present and try again
      sinaica_accept_modal_if_any(session)
      btns <- sinaica_find_btns(session)
    }
    if (is.null(btns$csv)) {
      # If we still can't see it, give the page a tiny chance and try again.
      if (Sys.time() > t_end) stop("CSV button not present before timeout.")
      Sys.sleep(1.0)
      next
    }
    
    msg <- sprintf("            …Clicking CSV (attempt %d)", attempt)
    message(msg)
    ok_click <- try(btns$csv$click(), silent = TRUE)
    if (inherits(ok_click, "try-error")) {
      # fall back to JS click on the real element
      sinaica_click_el(session, btns$csv)
    }
    
    # Short polling window after each click (don’t block for long)
    got <- try(
      wait_for_new_download(
        dir       = downloads_root,
        before    = before,
        pattern   = "\\.csv$",
        quiet_sec = 2,
        timeout   = min(6, as.numeric(difftime(t_end, Sys.time(), units = "secs")))
      ),
      silent = TRUE
    )
    if (!inherits(got, "try-error")) return(got)
    
    # Not yet — wait a bit then re-click
    if (Sys.time() > t_end) stop("No download detected before timeout.")
    Sys.sleep(click_every)
  }
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_cleanup_downloads
#' @param dir            directory to tidy (e.g., downloads_root)
#' @param grace_sec      only delete files older than this many seconds
#' @param patterns       filename regex patterns to remove
#' @return   integer number of files deleted
#' @Purpose : Remove stale CSVs and temporary browser artifacts left by failed clicks.
# Note     : Non-recursive on purpose: we do NOT touch subdirectories (e.g., your subdir).
# --------------------------------------------------------------------------------------------
sinaica_cleanup_downloads <- function(
    dir,
    grace_sec = 120,
    patterns = c("\\.csv$", "\\.csv\\.part$", "\\.part$", "\\.tmp$",
                 "\\.crdownload$", "\\.download$")
) {
  now <- Sys.time()
  # list only top-level files inside downloads_root (no recursion!)
  paths <- list.files(dir, all.files = FALSE, full.names = TRUE, recursive = FALSE)
  if (!length(paths)) return(0L)
  
  # union of patterns, case-insensitive
  pat_union <- paste0("(", paste(patterns, collapse = ")|("), ")")
  match_idx <- grep(pat_union, basename(paths), ignore.case = TRUE)
  if (!length(match_idx)) return(0L)
  
  info <- file.info(paths[match_idx])
  old  <- which(!is.na(info$mtime) & difftime(now, info$mtime, "secs") > grace_sec)
  if (!length(old)) return(0L)
  
  unlink(paths[match_idx][old], force = TRUE)
  length(old)
}
# ============================================================================================
# RAW (“Datos crudos”) HELPERS
# ============================================================================================
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_open_datos_crudos
#' @param session           SeleniumSession
#' @param base_url          SINAICA base (e.g., "https://sinaica.inecc.gob.mx/scica/")
#' @param timeout_page      seconds to wait for on-load readiness
#' @param timeout_ctrl      seconds to wait for first control on raw page
#' @return   invisible(TRUE) or error
#' @Purpose : Navigate to base URL, open “Módulos ▸ Datos crudos”, and wait controls.
# --------------------------------------------------------------------------------------------
sinaica_raw_open_datos_crudos <- function(session, base_url,
                                          timeout_page = 10, timeout_ctrl = 10) {
  session$navigate(base_url)
  wait_ready(session, timeout_page)
  
  # Open "Módulos" dropdown then click "Datos crudos"
  ok_open <- try(
    session$find_element(
      "xpath",
      "//a[contains(@class,'dropdown-toggle') and contains(normalize-space(.),'Módulos')]"
    )$click(),
    silent = TRUE
  )
  
  ok_click <- try(
    session$find_element(
      "xpath",
      "//a[@href='/data.php?tipo=C' and normalize-space(.)='Datos crudos']"
    )$click(),
    silent = TRUE
  )
  if (inherits(ok_open, "try-error") || inherits(ok_click, "try-error")) {
    # Fallback: find by text only
    sinaica_js_click_text(
      session,
      paste0(
        "//a[contains(@href,'data.php?tipo=C') ",
        "and contains(normalize-space(.),'Datos crudos')]"
      )
    )
  }
  
  # Wait a key control on the raw page
  wait_for(session, "css selector", "button[data-id='estacion']", timeout_ctrl)
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_open_dropdown
#' @param session       SeleniumSession
#' @param data_id       one of "estacion" or "parametro"
#' @param timeout       seconds to wait for the opened menu
#' @return   invisible(TRUE) or error
#' @Purpose : Open a Bootstrap-select dropdown (by data-id) and ensure items are visible.
# --------------------------------------------------------------------------------------------
sinaica_raw_open_dropdown <- function(session, data_id = c("estacion","parametro"),
                                      timeout = 8) {
  data_id <- match.arg(data_id)
  btn <- wait_for(
    session, "css selector", sprintf("button[data-id='%s']", data_id), timeout
  )
  try(btn$click(), silent = TRUE)
  
  # Wait until the inner <ul> has at least 1 <li> (header or option)
  t0 <- Sys.time()
  repeat {
    n <- try(
      session$execute_script(
        paste0(
          "var b=document.querySelector(\"button[data-id='", data_id, "']\");",
          "if(!b) return 0;",
          "var root=b.closest('.bootstrap-select');",
          "if(!root) return 0;",
          "var ul=root.querySelector('ul.dropdown-menu.inner');",
          "if(!ul) return 0;",
          "return ul.children.length||0;"
        )
      )[[1]],
      silent = TRUE
    )
    if (!inherits(n, "try-error") && is.finite(n) && n > 0) break
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout)
      stop("Dropdown '", data_id, "' did not open or has no items.")
    Sys.sleep(0.25)
  }
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_list_networks_and_stations
#' @param session      SeleniumSession
#' @return   data.frame(red_text, red_slug, station_text, station_slug)
#' @Purpose : Read the “Estación” dropdown content as pairs (Red, Estación). Red slug is the
#            site header after “Red: ”, normalized via sinaica_slugify().
# --------------------------------------------------------------------------------------------
sinaica_raw_list_networks_and_stations <- function(session) {
  # Ensure dropdown is open
  try(sinaica_raw_open_dropdown(session, "estacion", timeout = 8), silent = TRUE)
  
  raw <- session$execute_script(
    "
    function normSpaces(s){ return (s||'').toString().replace(/\\s+/g,' ').trim(); }
    function stripRedPrefix(s){
      s = normSpaces(s);
      var i = s.indexOf(':');
      if(i>=0) s = s.slice(i+1);
      return normSpaces(s);
    }
    var btn = document.querySelector(\"button[data-id='estacion']\");
    if(!btn) return '[]';
    var root = btn.closest('.bootstrap-select');
    if(!root) return '[]';
    var ul = root.querySelector('ul.dropdown-menu.inner');
    if(!ul) return '[]';
    var lis = ul.querySelectorAll('li');
    var out = [];
    var curRed = null;
    for (var i=0;i<lis.length;i++){
      var li = lis[i];
      if(li.classList.contains('dropdown-header')){
        var ht = li.querySelector('.text');
        curRed = stripRedPrefix(ht ? ht.textContent : li.textContent);
      } else if(li.classList.contains('divider')){
        continue;
      } else {
        var a = li.querySelector('a .text') || li.querySelector('a');
        var st = normSpaces(a ? a.textContent : '');
        if(curRed && st){ out.push([curRed, st]); }
      }
    }
    return JSON.stringify(out);
    "
  )[[1]]
  
  arr <- try(jsonlite::fromJSON(raw), silent = TRUE)
  if (inherits(arr, "try-error") || !length(arr)) {
    return(data.frame(
      red_text     = character(0),
      red_slug     = character(0),
      station_text = character(0),
      station_slug = character(0)
    ))
  }
  df <- as.data.frame(arr, stringsAsFactors = FALSE)
  names(df) <- c("red_text","station_text")
  df$red_slug     <- vapply(df$red_text,     sinaica_slugify, character(1))
  df$station_slug <- vapply(df$station_text, sinaica_slugify, character(1))
  df[, c("red_text","red_slug","station_text","station_slug")]
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_select_station
#' @param session           SeleniumSession
#' @param red_slug          network slug (e.g., 'atitalaquia'); see list helper
#' @param station_text      exact visible station name inside that red
#' @param timeout           seconds to wait after click
#' @return   TRUE if clicked; FALSE otherwise
#' @Purpose : Click a station option under the specified Red header. Matching for the Red
#            is by slug; station is by exact visible text.
# --------------------------------------------------------------------------------------------
sinaica_raw_select_station <- function(session, red_slug, station_text, timeout = 5) {
  sinaica_raw_open_dropdown(session, "estacion", timeout = 8)
  js <- paste0(
    "
    function slug(s){
      s=(s||'').toString().normalize('NFD').replace(/\\p{Diacritic}/gu,'');
      s=s.replace(/[^A-Za-z0-9]+/g,'_').replace(/^_+|_+$/g,'').toLowerCase();
      return s.replace(/_+/g,'_');
    }
    function norm(s){ return (s||'').toString().replace(/\\s+/g,' ').trim(); }

    var wantRed = ", jsonlite::toJSON(red_slug, auto_unbox = TRUE), ";
    var wantSta = ", jsonlite::toJSON(station_text, auto_unbox = TRUE), ";

    var btn = document.querySelector(\"button[data-id='estacion']\");
    if(!btn) return false;
    var root = btn.closest('.bootstrap-select');
    if(!root) return false;
    var ul = root.querySelector('ul.dropdown-menu.inner');
    if(!ul) return false;

    var lis = ul.querySelectorAll('li');
    var curRed = null;
    for (var i=0;i<lis.length;i++){
      var li = lis[i];
      if(li.classList.contains('dropdown-header')){
        var ht = li.querySelector('.text');
        var txt = ht ? ht.textContent : li.textContent;
        // strip 'Red:' prefix
        var p = txt.indexOf(':'); if(p>=0) txt = txt.slice(p+1);
        curRed = slug(norm(txt));
      } else if(li.classList.contains('divider')) {
        continue;
      } else {
        var a = li.querySelector('a .text') || li.querySelector('a');
        var st = norm(a ? a.textContent : '');
        if(curRed===wantRed && st===wantSta){
          try{ a.click(); return true; }catch(_){ return false; }
        }
      }
    }
    return false;
    "
  )
  ok <- isTRUE(session$execute_script(js)[[1]])
  if (ok) Sys.sleep(0.3)
  ok
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_list_parametros
#' @param session      SeleniumSession
#' @return   character vector of parameter names (visible text)
#' @Purpose : Open and read the “Parámetro” dropdown options.
# --------------------------------------------------------------------------------------------
sinaica_raw_list_parametros <- function(session) {
  try(sinaica_raw_open_dropdown(session, "parametro", timeout = 8), silent = TRUE)
  raw <- session$execute_script(
    "
    function norm(s){ return (s||'').toString().replace(/\\s+/g,' ').trim(); }
    var btn = document.querySelector(\"button[data-id='parametro']\");
    if(!btn) return '[]';
    var root = btn.closest('.bootstrap-select');
    if(!root) return '[]';
    var ul = root.querySelector('ul.dropdown-menu.inner');
    if(!ul) return '[]';
    var as = ul.querySelectorAll('li a .text, li a');
    var out = [];
    for (var i=0;i<as.length;i++){
      var t = norm(as[i].textContent);
      if(t) out.push(t);
    }
    return JSON.stringify(out);
    "
  )[[1]]
  arr <- try(jsonlite::fromJSON(raw), silent = TRUE)
  arr  <- unique(arr)
  if (inherits(arr, "try-error")) character(0) else as.character(arr)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_select_parametro
#' @param session       SeleniumSession
#' @param name          visible text (e.g., "Ozono")
#' @return   TRUE if clicked; FALSE otherwise
#' @Purpose : Select a parameter by its visible name in the dropdown.
# --------------------------------------------------------------------------------------------
sinaica_raw_select_parametro <- function(session, name) {
  sinaica_raw_open_dropdown(session, "parametro", timeout = 8)
  js <- paste0(
    "
    function norm(s){ return (s||'').toString().replace(/\\s+/g,' ').trim(); }
    var want = ", jsonlite::toJSON(name, auto_unbox = TRUE), ";
    var btn = document.querySelector(\"button[data-id='parametro']\");
    if(!btn) return false;
    var root = btn.closest('.bootstrap-select'); if(!root) return false;
    var a = root.querySelector(\"ul.dropdown-menu.inner li a .text\");
    var as = root.querySelectorAll('ul.dropdown-menu.inner li a');
    for (var i=0;i<as.length;i++){
      var t = norm(as[i].textContent);
      if(t===want){ try{as[i].click();return true;}catch(_){return false;} }
    }
    return false;
    "
  )
  isTRUE(session$execute_script(js)[[1]])
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_set_datobase_hourly
#' @param session      SeleniumSession
#' @return   "ok" if set to hourly; "none" if only dashed placeholder; "absent" if no select
#' @Purpose : If #slcDatoBase exists and offers options, pick “Concentraciones horarias”.
# --------------------------------------------------------------------------------------------
sinaica_raw_set_datobase_hourly <- function(session) {
  raw <- try(
    session$execute_script(
      "
      function norm(s){ return (s||'').toString().replace(/\\s+/g,' ').trim(); }
      var sel=document.getElementById('slcDatoBase');
      if(!sel) return 'absent';
      var n=sel.options.length;
      if(n===0) return 'none';
      if(n===1 && /-\\s-/.test(sel.options[0].textContent)) return 'none';

      var targetIndex = -1;
      for (var i=0;i<n;i++){
        var t = norm(sel.options[i].textContent);
        if (/^concentraciones\\s+horarias$/i.test(t)) { targetIndex = i; break; }
        if (sel.options[i].value==='1') { targetIndex = i; } // fallback
      }
      if (targetIndex<0) targetIndex = 0;
      sel.selectedIndex = targetIndex;
      sel.dispatchEvent(new Event('input',{bubbles:true}));
      sel.dispatchEvent(new Event('change',{bubbles:true}));
      return 'ok';
      "
    )[[1]],
    silent = TRUE
  )
  if (inherits(raw, "try-error")) "absent" else as.character(raw)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_set_fecha_inicio
#' @param session        SeleniumSession
#' @param start_iso      "YYYY-MM-DD" (default "2023-01-01")
#' @return   invisible(TRUE)
#' @Purpose : Set #fechaIni directly (datepicker-friendly) and fire change/input events.
# --------------------------------------------------------------------------------------------
sinaica_raw_set_fecha_inicio <- function(session, start_iso = "2023-01-01") {
  session$execute_script(
    paste0(
      "var d=document.getElementById('fechaIni');",
      "if(d){ d.value=", jsonlite::toJSON(start_iso, auto_unbox = TRUE), ";",
      " d.dispatchEvent(new Event('input',{bubbles:true}));",
      " d.dispatchEvent(new Event('change',{bubbles:true})); }"
    )
  )
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_set_rango_best
#' @param session      SeleniumSession
#' @return   character selected label (e.g., "1 año") or NA if control absent
#' @Purpose : Prefer “1 año” in #rango; otherwise pick the largest available span.
# --------------------------------------------------------------------------------------------
sinaica_raw_set_rango_best <- function(session) {
  raw <- try(
    session$execute_script(
      "
      function norm(s){ return (s||'').toString().replace(/\\s+/g,' ').trim(); }
      var sel=document.getElementById('rango');
      if(!sel) return '';
      var n=sel.options.length, bestI=-1, bestScore=-1, chosen='';
      for (var i=0;i<n;i++){
        var t = norm(sel.options[i].textContent);
        if (/^1\\s*a[nñ]o$/i.test(t)) { bestI=i; chosen=t; break; }
        var v = parseInt(sel.options[i].value||'0',10);
        if (isFinite(v) && v>bestScore){ bestScore=v; bestI=i; chosen=t; }
      }
      if (bestI<0) return '';
      sel.selectedIndex=bestI;
      sel.dispatchEvent(new Event('input',{bubbles:true}));
      sel.dispatchEvent(new Event('change',{bubbles:true}));
      return chosen;
      "
    )[[1]],
    silent = TRUE
  )
  if (inherits(raw, "try-error")) return(NA_character_)
  z <- as.character(raw %||% "")
  if (!nzchar(z)) NA_character_ else z
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_click_actualizar
#' @param session      SeleniumSession
#' @return   invisible(TRUE) or error
#' @Purpose : Click the “Actualizar” button (#actualiza).
# --------------------------------------------------------------------------------------------
sinaica_raw_click_actualizar <- function(session) {
  btn <- wait_for(session, "css selector", "#actualiza", timeout = 10)
  try(btn$click(), silent = TRUE)
  invisible(TRUE)
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_wait_descarga_ready
#' @param session      SeleniumSession
#' @param timeout      seconds to wait for the “Descarga Datos” button
#' @return   TRUE if visible; FALSE otherwise
#' @Purpose : Wait until #descDatos appears (or becomes visible) after Actualizar.
# --------------------------------------------------------------------------------------------
sinaica_raw_wait_descarga_ready <- function(session, timeout = 45) {
  t0 <- Sys.time()
  repeat {
    ok <- try(
      session$execute_script(
        "var e=document.getElementById('descDatos'); if(!e) return false;
         var s=window.getComputedStyle(e);
         var r=e.getBoundingClientRect();
         return s && s.display!=='none' && s.visibility!=='hidden' &&
                r.width>0 && r.height>0;"
      )[[1]],
      silent = TRUE
    )
    if (!inherits(ok, "try-error") && isTRUE(ok)) return(TRUE)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) break
    Sys.sleep(0.4)
  }
  FALSE
}
# --------------------------------------------------------------------------------------------
# Function : sinaica_raw_click_descarga
#' @param session      SeleniumSession
#' @return   TRUE if click attempted; FALSE if #descDatos not found
#' @Purpose : Click the “Descarga Datos” button (span#descDatos). The caller should then use
#            wait_for_new_download(...) as in your SINAICA CSV flow.
# --------------------------------------------------------------------------------------------
sinaica_raw_click_descarga <- function(session) {
  b <- try(session$find_element("css selector", "#descDatos"), silent = TRUE)
  if (inherits(b, "try-error")) return(FALSE)
  try(b$click(), silent = TRUE)
  TRUE
}
# --------------------------------------------------------------------------------------------
# Function: inegi_census_2020_ampliado_links
#' @return     tibble(area, slug, filename, href) for the 3 requested areas
#' @Purpose   : Hardcode the official CSV ZIP paths (relative → absolute).
# --------------------------------------------------------------------------------------------
inegi_census_2020_ampliado_links <- function() {
  base <- "https://www.inegi.org.mx"
  paths <- c(
    "Ciudad de México" = paste0("/contenidos/programas/ccpv/2020/microdatos/",
    "Censo2020_CA_cdmx_csv.zip"),
    "Hidalgo"          = paste0("/contenidos/programas/ccpv/2020/microdatos/",
    "Censo2020_CA_hgo_csv.zip"),
    "México"           = paste0("/contenidos/programas/ccpv/2020/microdatos/",
    "Censo2020_CA_mex_csv.zip")
  )
  slug <- c("Ciudad de México" = "cdmx", "Hidalgo" = "hgo", "México" = "mex")
  tibble::tibble(
    area     = names(paths),
    slug     = unname(slug[names(paths)]),
    filename = basename(paths),
    href     = paste0(base, unname(paths))
  )
}
# --------------------------------------------------------------------------------------------
# Function: .http_retry_get_zip
#' @param      url, dest, retries, quiet, referer
#' @return     list(code=<http code>, bytes=<file size or NA>)
#' @Purpose   : Robust GET with retries and disk write (httr::RETRY).
# --------------------------------------------------------------------------------------------
.http_retry_get_zip <- function(url, dest, retries = 5, quiet = FALSE,
                                referer = NULL) {
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  ua <- httr::user_agent(
    sprintf("R/%s (%s) IDB-AirMonitoring",
            getRversion(), R.version$platform)
  )
  hdrs <- if (is.null(referer)) NULL else httr::add_headers(Referer = referer)
  rq <- httr::RETRY(
    verb        = "GET",
    url         = url,
    ua,
    hdrs,
    httr::write_disk(path = dest, overwrite = TRUE),
    httr::progress(type = if (quiet) "none" else "down"),
    times       = as.integer(retries),
    terminate_on = c(200L),
    quiet       = quiet,
    httr::timeout(60 * 60)  # up to 60 min
  )
  code  <- httr::status_code(rq)
  bytes <- suppressWarnings(file.size(dest))
  list(code = code, bytes = bytes)
}

# ============================================================================================
#  CDMX-specific functions - downloading main function and tiny helpers
# ============================================================================================

# --------------------------------------------------------------------------------------------
# Function: cdmx_download_geography
#' @param base_url INEGI catalogue page or direct integrated ZIP URL.
#' @param download_dir Folder for the preserved source archive.
#' @param overwrite_zip Explicitly refresh an existing archive.
#' @param quiet Suppress progress messages.
#' @return Source archive path; no preparation or derived output.
cdmx_download_geography <- function(base_url = cdmx_cfg$base_url_shp,
    download_dir = here::here(cdmx_cfg$dl_dir, "metro_area"),
    overwrite_zip = FALSE, quiet = FALSE) {
  dir.create(download_dir, recursive = TRUE, showWarnings = FALSE)
  # 3) Small helper to probe HTTP existence quickly
  .url_exists <- function(u) {
    ua <- httr::user_agent(
      sprintf("R (%s) / IDB-AirMonitoring",
              paste(R.version$platform, R.version$version.string))
    )
    resp <- try(
      httr::RETRY("HEAD", u, ua, times = 3, quiet = TRUE, httr::timeout(20)),
      silent = TRUE
    )
    if (inherits(resp, "try-error")) return(FALSE)
    sc <- httr::status_code(resp)
    isTRUE(sc >= 200 && sc < 400)
  }
  
  # 4) Resolve ficha page -> direct integrated ZIP URL (or accept direct .zip)
  get_zip_url <- function(u) {
    if (grepl("\\.zip$", u, ignore.case = TRUE)) return(u)
    
    base_host <- "https://www.inegi.org.mx"
    if (!quiet) message("Scraping ficha page for integrated ZIP...")
    
    upc <- {
      m <- regexpr("upc=([0-9]+)", u, perl = TRUE)
      if (m > 0) sub(".*upc=([0-9]+).*", "\\1", u) else NA_character_
    }
    
    href <- character(0)
    pg <- try(xml2::read_html(u), silent = TRUE)
    if (!inherits(pg, "try-error")) {
      href <- rvest::html_attr(rvest::html_elements(pg, "a[href]"), "href")
      href <- href[!is.na(href)]
    }
    
    j <- grep("integrado\\.zip$", href, ignore.case = TRUE)
    if (length(j)) {
      rel <- href[j[1]]
      return(if (grepl("^https?://", rel)) rel else paste0(base_host, rel))
    }
    
    if (!is.na(upc) && nzchar(upc)) {
      guess <- paste0(
        base_host, "/contenidos/productos/prod_serv/contenidos/",
        "espanol/bvinegi/productos/geografia/marcogeo/",
        upc, "/mg_2024_integrado.zip"
      )
      if (.url_exists(guess)) return(guess)
    }
    
    stop("Could not locate 'integrado.zip'. Pass a direct .zip URL.")
  }
  
  zip_name <- if (grepl("\\.zip$", base_url, ignore.case = TRUE)) {
    basename(base_url)
  } else "mg_2024_integrado.zip"
  zip_path <- file.path(download_dir, zip_name)
  # 5) Download integrated ZIP (robust with retry)
  if (!file.exists(zip_path) || isTRUE(overwrite_zip)) {
    zip_url <- get_zip_url(base_url)
    if (!quiet) message("Downloading: ", zip_url)
    ua <- httr::user_agent(
      sprintf("R (%s) / IDB-AirMonitoring",
              paste(R.version$platform, R.version$version.string))
    )
    req <- httr::RETRY(
      "GET", zip_url, ua,
      httr::write_disk(zip_path, overwrite = TRUE),
      httr::progress(type = if (quiet) "none" else "down"),
      times = 5, terminate_on = c(200L), quiet = quiet,
      httr::timeout(60 * 30)
    )
    if (httr::status_code(req) != 200L) {
      stop("HTTP ", httr::status_code(req), " downloading: ", zip_url)
    }
    record_source_acquisition(zip_path, zip_url, "2024")
    if (!quiet) message("Saved: ", zip_path)
  } else if (!quiet) {
    message("ZIP already present (skip): ", zip_path)
  }
  
  zip_path
}


# ------------------------------------------------------------------------------------------
# Function: cdmx_prepare_metro_area
#' @param source_zip Preserved INEGI 2024 archive; consumed exactly as supplied.
#' @param level Municipality or AGEB layer.
#' @param keep_municipality Municipality CVEGEO identifiers to retain.
#' @param quiet Suppress progress messages.
#' @return An sf object; no acquisition or analytical output writes.
#' @details Retains INEGI CRS EPSG:6372 and padded municipality identifiers.
#   This provider CRS is not the metric CRS for distance calculations. Extraction
#   uses a temporary directory; save separately with write_geopackage().
cdmx_prepare_metro_area <- function(source_zip, level = c("municipality", "ageb"),
    keep_municipality = cdmx_cfg$cities_in_metro, quiet = FALSE) {
  require_local_sources(source_zip,
    "geographic acquisition in scripts/download_data/inputs/download_cdmx_data.R")
  level <- match.arg(level)
  Sys.setlocale("LC_CTYPE", "en_US.UTF-8")
  keep_chr <- sprintf("%05d", keep_municipality)
  keep_chr <- gsub("[^0-9]", "", as.character(keep_chr))
  zip_path <- source_zip
  # 6) Prepare extraction directory
  exdir <- tempfile("cdmx_geography_")
  on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)
  
  # 7) List entries (avoid extracting files with bad encodings)
  list_names <- NULL
  lst <- try(utils::unzip(zip_path, list = TRUE), silent = TRUE)
  if (!inherits(lst, "try-error")) {
    list_names <- lst$Name
  } else {
    zz <- try(
      system2("unzip", c("-Z", "-1", zip_path), stdout = TRUE, stderr = TRUE),
      silent = TRUE
    )
    if (!inherits(zz, "try-error")) list_names <- zz
  }
  if (is.null(list_names) || !length(list_names)) {
    stop("Could not list ZIP entries (encoding issue?).")
  }
  
  # 8) Select the shapefile parts for the requested layer
  #    level = "municipality" -> '..mun.*'   level = "ageb" -> '..a.*'
  layer_tok <- if (level == "ageb") "a" else "mun"
  exts_pat  <- "(shp|dbf|shx|prj|cpg)$"
  layer_pat <- paste0(
    "(?i)(^|/)conjunto_de_datos/[^/]*/?0?0?", layer_tok, "\\.", exts_pat
  )
  sel <- grep(layer_pat, list_names, perl = TRUE, useBytes = TRUE)
  if (!length(sel)) {
    layer_pat2 <- paste0(
      "(?i)(^|/)conjunto_de_datos/0?0?", layer_tok, "\\.", exts_pat
    )
    sel <- grep(layer_pat2, list_names, perl = TRUE, useBytes = TRUE)
  }
  if (!length(sel)) {
    stop("No '", layer_tok, "' files (*", layer_tok,
         ".{shp,dbf,shx,prj,cpg}) found in ZIP.")
  }
  need_files <- list_names[sel]
  
  # 9) Extract only the selected files (fallback to system 'unzip' if needed)
  ext_try <- try(
    utils::unzip(zipfile = zip_path, exdir = exdir,
                 files = need_files, overwrite = TRUE),
    silent = TRUE
  )
  if (inherits(ext_try, "try-error")) {
    args <- c("-qq", zip_path, need_files, "-d", exdir)
    z2 <- try(system2("unzip", args, stdout = TRUE, stderr = TRUE),
              silent = TRUE)
    if (inherits(z2, "try-error")) {
      stop("Failed to extract '", layer_tok, "' shapefile (encoding).")
    }
  }
  
  # 10) Locate the .shp path and read as sf
  shp_rel <- need_files[grepl("(?i)\\.shp$", need_files, useBytes = TRUE)]
  if (!length(shp_rel)) {
    stop("SHP part of the '", layer_tok, "' layer not found.")
  }
  shp_path <- file.path(exdir, shp_rel[1])
  
  g <- suppressMessages(
    sf::st_read(shp_path, quiet = TRUE, stringsAsFactors = FALSE)
  )
  
  # 11) Filter by municipality (ENT+MUN) and standardize output columns
  if (level == "municipality") {
    if (!"CVEGEO" %in% names(g)) {
      stop("Expected column 'CVEGEO' not found in the municipal layer.")
    }
    g <- dplyr::mutate(
      g, CVEGEO = gsub("[^0-9]", "", as.character(.data$CVEGEO))
    )
    g_sel <- dplyr::filter(g, .data$CVEGEO %in% keep_chr)
    if (nrow(g_sel) == 0L) {
      stop("Filter produced 0 rows. Check your keep_municipality values.")
    }
    g_sel <- g_sel |>
      dplyr::mutate(MUN = CVE_MUN, CVE_MUN = CVEGEO) |>
      dplyr::select(CVE_MUN, CVE_ENT, MUN, NOMGEO, geometry)
  } else {
    req_cols <- c("CVEGEO", "CVE_ENT", "CVE_MUN")
    miss <- setdiff(req_cols, names(g))
    if (length(miss)) {
      stop("Missing columns in AGEB layer: ",
           paste(miss, collapse = ", "), ".")
    }
    # Municipality key = ENT (2 chr) + MUN (3 chr); matched against keep_chr.
    # This is the first 5 digits of CVEGEO, NOT CVE_LOC (see notes).
    g <- dplyr::mutate(
      g,
      muni_key = paste0(
        sprintf("%02d", as.integer(gsub("[^0-9]", "", .data$CVE_ENT))),
        sprintf("%03d", as.integer(gsub("[^0-9]", "", .data$CVE_MUN)))
      )
    )
    g_sel <- dplyr::filter(g, .data$muni_key %in% keep_chr)
    if (nrow(g_sel) == 0L) {
      stop("Filter produced 0 rows. Check your keep_municipality values.")
    }
    g_sel <- g_sel |>
      dplyr::mutate(MUN     = gsub("[^0-9]", "", as.character(CVE_MUN)),
                    CVE_MUN = muni_key) |>
      dplyr::select(CVEGEO, CVE_MUN, CVE_ENT, MUN, CVE_LOC,
                    CVE_AGEB, AMBITO, geometry)
  }
  
  invisible(g_sel)
}


# ------------------------------------------------------------------------------------------
# Function: cdmx_scrape_station_catalog
#' @param page_url             string; page that contains the "Catálogo estaciones" link
#' @param harmonize_map        named chr vec (optional) to rename station display names
#' @param verbose              logical; print progress (default TRUE)
#' @param out_dir              string; directory to write outputs (created if missing)
#' @param out_name             string; base filename *without* extension
#' @param write_rds            logical; write .rds (default FALSE)
#' @param write_parquet        logical; write .parquet via {arrow} (default TRUE)
#' @param write_csv            logical; write .csv (default FALSE)
#' @return     tibble with columns:
#              entity, station, code, lon, lat, altitude_m, notes, id_station, source_url
#' @Purpose  : Scrape the "Catálogo estaciones" for CDMX and read CSV (Latin-1 -> UTF-8),
#              and return a clean tibble with station metadata (code, name, lat/lon, etc.).
#' @Written_on: 2025-09-04
# --------------------------------------------------------------------------------------------
cdmx_scrape_station_catalog <- function(
    page_url,
    harmonize_map = c(),
    verbose       = TRUE,
    out_dir,
    out_name,
    write_rds     = FALSE,
    write_parquet = TRUE,
    write_csv     = FALSE
) {
  # -- 0) Small helpers ---------------------------------------------------------
  
  `%||%`    <- function(a, b) if (!is.null(a)) a else b
  msg       <- function(...) if (isTRUE(verbose)) message(...)

  .clean_txt <- function(x) {
    x %>%
      stringr::str_replace_all("\u00A0", " ") %>%  # nbsp → space
      stringr::str_squish() %>%
      trimws()
  }
  
  # Build absolute URL and percent-encode spaces.
  .fix_url <- function(u, base) {
    u <- .clean_txt(u)
    if (!grepl("^https?://", u, ignore.case = TRUE)) {
      u <- xml2::url_absolute(u, base)
    }
    utils::URLencode(u, reserved = FALSE)
  }
  
  .ua <- httr::user_agent(
    sprintf("R/%s (%s) IDB-AirMonitoring",
            getRversion(), R.version$platform)
  )
  
  .to_num <- function(x) {
    readr::parse_number(
      x,
      locale = readr::locale(decimal_mark = ".", grouping_mark = ",")
    )
  }
  
  # Convert specific character columns from Latin-1 → UTF-8 safely.
  .to_utf8_cols <- function(df, cols) {
    for (cc in cols) {
      if (cc %in% names(df)) {
        df[[cc]] <- iconv(df[[cc]], from = "latin1", to = "UTF-8")
        df[[cc]][is.na(df[[cc]])] <- ""
        df[[cc]] <- .clean_txt(df[[cc]])
      }
    }
    df
  }
  
  # Heuristic: is this error one of the SSL chain/cert issues curl emits?
  .is_ssl_chain_err <- function(e) {
    msg <- tolower(paste0(conditionMessage(e), collapse = " "))
    any(grepl("ssl.*(certificate|cert).*unable.*issuer|",
              "peer certificate|certificate verify failed|",
              "self[- ]signed|unknown ca|unable to get local issuer",
              msg, perl = TRUE))
  }
  
  # ---- 0.1) Early exit: if requested outputs already exist, load and return --------------
  if (!missing(out_dir) && !missing(out_name) &&
      isTRUE(write_rds || write_parquet || write_csv)) {
    
    file_name <- basename(out_name)
    dir_path  <- file.path(out_dir, file_name)
    
    want <- c(
      if (isTRUE(write_parquet)) paste0(dir_path, ".parquet") else NULL,
      if (isTRUE(write_rds))     paste0(dir_path, ".rds")     else NULL,
      if (isTRUE(write_csv))     paste0(dir_path, ".csv")     else NULL
    )
    have_all <- length(want) > 0 && all(file.exists(want))
    
    if (have_all) {
      msg("-> Outputs already exist — loading and returning without scraping.")
      # Prefer Parquet → RDS → CSV
      fpq <- paste0(dir_path, ".parquet")
      frd <- paste0(dir_path, ".rds")
      fcs <- paste0(dir_path, ".csv")
      
      if (file.exists(fpq) && requireNamespace("arrow", quietly = TRUE)) {
        df <- arrow::read_parquet(fpq)
        return(tibble::as_tibble(df))
      } else if (file.exists(frd)) {
        df <- readRDS(frd)
        return(tibble::as_tibble(df))
      } else if (file.exists(fcs)) {
        df <- readr::read_csv(fcs, show_col_types = FALSE, progress = FALSE)
        return(tibble::as_tibble(df))
      }
      # If we somehow couldn't load, fall through to scraping.
      msg("[warn] Existing files found but could not be read; proceeding to scrape.")
    }
  }
  
  # -- 1) Fetch page and locate the CSV link -----------------------------------
  
  if (isTRUE(verbose)) message("Fetching page: ", page_url)
  
  # Robust fetch (httr only), then parse raw → HTML. This is from the helper functions
  # Works in Docker & local.
  resp_page <- suppressWarnings(.http_retry_get_robust(
    page_url, .ua, timeout_sec = 45, verbose = verbose, allow_insecure_fallback = TRUE
  ))
  doc <- xml2::read_html(httr::content(resp_page, as = "raw"))
  
  # Get the necessary elements
  a_tags <- rvest::html_elements(doc, "a")
  a_txt  <- tolower(rvest::html_text2(a_tags))
  a_href <- rvest::html_attr(a_tags, "href")
  
  hit <- which(
    stringr::str_detect(a_txt, "cat[aá]logo\\s+estaciones") &
      stringr::str_detect(tolower(a_href %||% ""), "\\.csv\\b")
  )
  if (!length(hit)) {
    stop("Could not find the 'Catálogo estaciones' CSV link on the page.")
  }
  
  csv_url <- .fix_url(a_href[hit[1]], base = page_url)
  if (isTRUE(verbose)) message("CSV link: ", csv_url)
  
  # -- 2) Download CSV robustly -------------------------------------------------
  
  # Same robust pattern for the CSV (scoped insecure fallback if needed)
  resp_csv <- suppressWarnings(.http_retry_get_robust(
    csv_url, .ua, timeout_sec = 60, verbose = verbose, allow_insecure_fallback = TRUE
  ))
  tmp_csv <- tempfile(fileext = ".csv")
  writeBin(httr::content(resp_csv, as = "raw"), tmp_csv)
  
  # -- 3) Find the header line number (tolerant to encoding) -------------------
  # Read raw lines without assuming UTF-8; use CP1252/Latin1 which matches site.
  # We only need the header index; warnings about bytes are acceptable here.
  
  lines_guess <- try(
    readLines(tmp_csv, encoding = "CP1252", warn = FALSE),
    silent = TRUE
  )
  if (inherits(lines_guess, "try-error") || !length(lines_guess)) {
    lines_guess <- try(
      readLines(tmp_csv, encoding = "latin1", warn = FALSE),
      silent = TRUE
    )
  }
  if (inherits(lines_guess, "try-error") || !length(lines_guess)) {
    stop("Failed to read the CSV to locate the header line.")
  }
  
  # Locate "cve_estac,nom_estac," ignoring case and leading spaces.
  hdr_idx <- suppressWarnings(
    grep("^\\s*cve_estac\\s*,\\s*nom_estac\\s*,",
         lines_guess, ignore.case = TRUE)
  )
  if (!length(hdr_idx)) {
    stop("Could not find the CSV header line.")
  }
  hdr_idx <- hdr_idx[1L]
  
  # -- 4) Parse the CSV directly from file (no string building) ----------------
  # Critical change: readr parses the file with the correct encoding and we
  # skip any preface lines. This avoids building a giant UTF-8 string.
  
  raw_df <- readr::read_csv(
    file = tmp_csv,
    skip = hdr_idx - 1L,
    show_col_types = FALSE,
    locale = readr::locale(encoding = "Latin1",
                           decimal_mark = ".", grouping_mark = ",")
  )
  
  # -- 5) Normalize and ensure expected fields ---------------------------------
  names(raw_df) <- tolower(names(raw_df))
  need <- c("cve_estac","nom_estac","longitud","latitud",
            "alt","obs_estac","id_station")
  for (k in need) if (!k %in% names(raw_df)) raw_df[[k]] <- NA
  
  # Normalize character fields to UTF-8 for consistent outputs if needed
  chr_coding <- unique(Encoding(raw_df$nom_estac))
  if ("latin1" %in% chr_coding){
    raw_df <- .to_utf8_cols(raw_df, c("cve_estac","nom_estac","obs_estac",
                                      "id_station"))
  }
  
  df <- raw_df[, need]
  
  # -- 6) Clean values and standardize units -----------------------------------
  
  df <- df %>%
    dplyr::transmute(
      entity     = "CDMX",
      code       = .clean_txt(cve_estac),
      station    = .clean_txt(nom_estac),
      lon        = longitud,
      lat        = latitud,
      altitude_m = alt,
      notes      = .clean_txt(obs_estac),
      id_station = .clean_txt(id_station),
      source_url = csv_url
    ) %>%
    dplyr::mutate(
      # Mexico: lon negative (W), lat positive (N)
      lon = dplyr::case_when(!is.na(lon) & lon > 0 ~ -abs(lon), TRUE ~ lon),
      lat = dplyr::case_when(!is.na(lat) & lat < 0 ~  abs(lat), TRUE ~ lat)
    ) %>%
    dplyr::distinct(code, station, lat, lon, .keep_all = TRUE) %>%
    dplyr::arrange(station)
  
  # -- 7) Optional harmonization of names --------------------------------------
  
  if (length(harmonize_map)) {
    df$station <- dplyr::recode(df$station, !!!harmonize_map,
                                .default = df$station)
  }
  
  # -- 8) Summary ---------------------------------------------------------------
  
  if (isTRUE(verbose)) {
    message("===================================================================",
            "\n", "\n",
            "Rows: ", nrow(df),
            " | Unique stations: ", dplyr::n_distinct(df$station),
            " | With coords: ", sum(!is.na(df$lat) & !is.na(df$lon)))
  }
  
  # -- 9) Optional outputs ------------------------------------------------------
  if (!missing(out_dir) && !missing(out_name)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    
    if (isTRUE(write_rds)) {
      rds <- file.path(out_dir, paste0(out_name, ".rds"))
      saveRDS(df, rds, compress = "xz")
      if (verbose) message("Wrote RDS -> ", rds)
    }
    
    if (isTRUE(write_parquet)) {
      if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("Package 'arrow' is required for Parquet output.")
      }
      pq <- file.path(out_dir, paste0(out_name, ".parquet"))
      arrow::write_parquet(df, pq, compression = "zstd")
      if (verbose) message("Wrote Parquet -> ", pq)
    }
    
    if (isTRUE(write_csv)) {
      csv <- file.path(out_dir, paste0(out_name, ".csv"))
      readr::write_csv(df, csv)
      if (verbose) message("Wrote CSV -> ", csv)
    }
  } else if (isTRUE(verbose)) {
    message("No out_dir/out_name provided → returning tibble only.")
  }
  
  return(df)
}


# --------------------------------------------------------------------------------------------
# Function: cdmx_scrape_states_merge
#' @param station_in_cdmx        tibble; pre-scraped CDMX stations
#' @param base_url               string; landing with the state dropdown
#' @param states                 character; state names to scrape
#' @param container              TRUE if using docker-compose Selenium service
#' @param session                optional SeleniumSession (reuse if provided)
#' @param timeout_page           seconds to wait for page load
#' @param timeout_ctrl           seconds to wait for controls/table
#' @param wd_request_timeout_ms        per-request driver timeout
#' @param out_dir                string; directory to write outputs (created if missing)
#' @param out_name               string; base filename *without* extension
#' @param write_rds              logical; write .rds (default FALSE)
#' @param write_parquet          logical; write .parquet via {arrow} (default TRUE)
#' @param write_csv              logical; write .csv (default FALSE)
#' @param verbose                logical; print progress (default TRUE)
#' @return     tibble merged (CDMX + selected states)
#' @Purpose  : Open dropdown → click state → wait table (scroll-aware) → iterate stations.
#' @Written_on: 20/08/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
cdmx_scrape_states_merge <- function(
    station_in_cdmx,
    base_url  = cdmx_cfg$url_station_info,
    states    = c("Hidalgo", "México"),
    container = TRUE,
    session   = NULL,
    timeout_page = 25,
    timeout_ctrl = 25,
    wd_request_timeout_ms = 60000L,
    out_dir,
    out_name,
    write_rds       = FALSE,
    write_parquet   = TRUE,
    write_csv       = FALSE,
    verbose         = TRUE
) {
  `%||%`    <- function(a, b) if (!is.null(a)) a else b
  isTRUEtry <- function(x) isTRUE(try(x, silent = TRUE))
  msg       <- function(...) if (isTRUE(verbose)) message(...)
  
  # ---- 0) Early exit: if requested outputs already exist, load and return ----------------
  if (!missing(out_dir) && !missing(out_name) &&
      isTRUE(write_rds || write_parquet || write_csv)) {
    
    file_name <- basename(out_name)
    dir_path  <- file.path(out_dir, file_name)
    
    want <- c(
      if (isTRUE(write_parquet)) paste0(dir_path, ".parquet") else NULL,
      if (isTRUE(write_rds))     paste0(dir_path, ".rds")     else NULL,
      if (isTRUE(write_csv))     paste0(dir_path, ".csv")     else NULL
    )
    have_all <- length(want) > 0 && all(file.exists(want))
    
    if (have_all) {
      msg("-> Outputs already exist — loading and returning without scraping.")
      # Prefer Parquet → RDS → CSV
      fpq <- paste0(dir_path, ".parquet")
      frd <- paste0(dir_path, ".rds")
      fcs <- paste0(dir_path, ".csv")
      
      if (file.exists(fpq) && requireNamespace("arrow", quietly = TRUE)) {
        df <- arrow::read_parquet(fpq)
        return(tibble::as_tibble(df))
      } else if (file.exists(frd)) {
        df <- readRDS(frd)
        return(tibble::as_tibble(df))
      } else if (file.exists(fcs)) {
        df <- readr::read_csv(fcs, show_col_types = FALSE, progress = FALSE)
        return(tibble::as_tibble(df))
      }
      # If we somehow couldn't load, fall through to scraping.
      msg("[warn] Existing files found but could not be read; proceeding to scrape.")
    }
  }
  
  # Making sure the type the column in station_in_cdmx
  station_in_cdmx <- station_in_cdmx %>% 
    mutate(id_station = as.character(id_station))
  
  # ---- 1) Start / reuse Selenium ---------------------------------------------------------
  close_on_exit <- FALSE
  if (is.null(session)) {
    close_on_exit <- TRUE
    if (!container) {
      msg("Starting local Selenium on 4445…")
      cid <- system(
        paste0(
          "docker run -d -p 4445:4444 --shm-size=2g ",
          "selenium/standalone-firefox:4.34.0-20250717"
        ),
        intern = TRUE
      )
      on.exit(try(system(sprintf("docker rm -f %s", cid), intern = TRUE),
                  silent = TRUE), add = TRUE)
      sel_host <- "localhost"; sel_port <- 4445L
    } else {
      sel_host <- "selenium";  sel_port <- 4444L
    }
    
    dl_dir_container <- if (container) "/home/seluser/Downloads" else
      Sys.getenv("DOWNLOADS_DIR", here::here("data", "downloads"))
    
    caps <- list(
      browserName = "firefox",
      "moz:firefoxOptions" = list(
        prefs = list(
          "browser.download.folderList"     = 2L,
          "browser.download.dir"            = dl_dir_container,
          "browser.download.useDownloadDir" = TRUE,
          "browser.helperApps.neverAsk.saveToDisk" = paste(
            "text/csv", "application/csv", "application/vnd.ms-excel",
            "application/octet-stream", sep = ","
          ),
          "browser.download.manager.showWhenStarting" = FALSE,
          "browser.download.alwaysOpenPanel"         = FALSE,
          "pdfjs.disabled"                           = TRUE
        )
      ),
      timeouts = list(implicit = 0L, pageLoad = 120000L, script = 60000L)
    )
    
    ses_args <- list(
      browser      = "firefox",
      host         = sel_host,
      port         = sel_port,
      capabilities = caps
    )
    fml <- try(names(formals(selenium::SeleniumSession$new)), silent = TRUE)
    if (!inherits(fml, "try-error")) {
      if ("request_timeout" %in% fml) {
        ses_args$request_timeout <- as.integer(wd_request_timeout_ms)
      } else if ("http_timeout_ms" %in% fml) {
        ses_args$http_timeout_ms <- as.integer(wd_request_timeout_ms)
      }
    }
    session <- do.call(selenium::SeleniumSession$new, ses_args)
  }
  if (isTRUE(close_on_exit)) on.exit(session$close(), add = TRUE)
  
  # ---- 2) Navigate to landing ------------------------------------------------------------
  session$navigate(base_url)
  wait_ready(session, timeout_page)
  
  out_rows <- list()
  
  # ---- 3) Loop for states ---------------------------------------------------------------
  for (state_name in states) {
    msg("State: ", state_name)
    
    # Fresh page each time (avoids residual overlays).
    session$navigate(base_url)
    wait_ready(session, timeout_page)
    
    ok_dd <- isTRUEtry(
      sinaica_open_state_dropdown(session, timeout = timeout_ctrl)
    )
    if (!ok_dd) {
      isTRUEtry(
        session$find_element(
          "css selector", "button.dropdown-toggle.btn-verde-index"
        )$click()
      )
      Sys.sleep(0.3)
      ok_dd <- isTRUEtry(
        sinaica_open_state_dropdown(session, timeout = timeout_ctrl)
      )
    }
    if (!ok_dd) stop("Could not open the 'Seleccionar estado' dropdown.")
    
    ok_sel <- isTRUEtry(sinaica_select_state(session, state_name))
    if (!ok_sel) {
      isTRUEtry(
        session$find_element(
          "css selector", "button.dropdown-toggle.btn-verde-index"
        )$click()
      )
      Sys.sleep(0.3)
      ok_sel <- isTRUEtry(sinaica_select_state(session, state_name))
    }
    if (!ok_sel) stop("Could not select state: ", state_name)
    
    # ---- 4) Wait stations table (scroll-aware) ------------------------------------------
    if (!sinaica_wait_state_table(session, timeout = timeout_ctrl + 20,
                                  min_rows = 1)) {
      stop("State table did not appear for: ", state_name)
    }
    
    # ---- 5) Read table and iterate Estación cells ---------------------------------------
    st_tbl <- sinaica_read_state_table(session)
    if (!nrow(st_tbl)) {
      msg("   [warn] No station table found for ", state_name, " — skipping.")
      next
    }
    msg(sprintf("   -> %d stations listed", nrow(st_tbl)))
    
    # ---- 6) For each station: open detail → wait detail → parse → append row ------------
    for (i in seq_len(nrow(st_tbl))) {
      est_id   <- st_tbl$est_id[i]
      st_name0 <- sinaica_clean_text(st_tbl$station[i])
      red_name <- sinaica_clean_text(st_tbl$red[i])
      
      msg(sprintf("      %s — %s (id=%s)", red_name, st_name0, est_id))
      
      css_cell <- sprintf("td.tdEst#est_%s", est_id)
      sinaica_scroll_into_view_sel(session, css_cell)
      el <- try(session$find_element("css selector", css_cell), silent = TRUE)
      if (inherits(el, "try-error")) {
        msg("         [warn] Station cell not found; skipping.")
        next
      }
      sinaica_click_el(session, el)
      
      if (!sinaica_wait_station_detail(session, timeout = timeout_ctrl)) {
        msg("         [warn] Detail table not visible; skipping.")
        isTRUEtry(session$execute_script("history.back();"))
        isTRUEtry(wait_for(
          session, "css selector", "td.tdEst[id^='est_']",
          timeout = timeout_ctrl
        ))
        next
      }
      
      det <- sinaica_read_station_detail(session)
      kv  <- det$kv %||% list()
      url <- det$url %||% session$execute_script("return location.href")[[1]]
      h3  <- det$h3 %||% ""
      
      nm <- sinaica_extract_name_code_from_h3(h3)
      st_name <- ifelse(is.na(nm$name) || !nzchar(nm$name), st_name0, nm$name)
      st_code <- ifelse(is.na(nm$code) || !nzchar(nm$code),
                        NA_character_, nm$code)
      
      coords <- sinaica_parse_coords(kv[["coordenadas"]] %||% "")
      alt_m  <- sinaica_parse_alt(kv[["altitud"]] %||% "")
      
      sys_txt  <- sinaica_clean_text(kv[["sistema de monitoreo"]] %||% "")
      ent_abbr <- sub(".*\\(([^\\)]+)\\).*", "\\1", sys_txt)
      ent_abbr <- if (identical(ent_abbr, sys_txt) || !nzchar(ent_abbr))
        toupper(substr(state_name, 1, 3)) else toupper(ent_abbr)
      
      out_rows[[length(out_rows) + 1L]] <- tibble::tibble(
        entity     = ent_abbr,
        code       = st_code,
        station    = st_name,
        lon        = coords[["lon"]],
        lat        = coords[["lat"]],
        altitude_m = alt_m,
        notes      = NA_character_,
        id_station = as.character(est_id),
        source_url = url
      )
      
      isTRUEtry(session$execute_script("history.back();"))
      isTRUEtry(wait_for(
        session, "css selector", "td.tdEst[id^='est_']",
        timeout = timeout_ctrl
      ))
      Sys.sleep(0.2)
    }
  }
  
  # ---- 7) Build merged tibble ------------------------------------------------------------
  new_df <- if (length(out_rows)) dplyr::bind_rows(out_rows) else
    tibble::tibble(
      entity=character(), code=character(), station=character(),
      lon=double(), lat=double(), altitude_m=double(), notes=character(),
      id_station=character(), source_url=character()
    )
  
  df <- dplyr::bind_rows(station_in_cdmx, new_df) %>%
    dplyr::distinct(entity, station, .keep_all = TRUE)
  
  # ---- 8) Summary -----------------------------------------------------------------------
  if (isTRUE(verbose)) {
    msg("===================================================================")
    msg(paste0(
      "Rows: ", nrow(df),
      " | Unique stations: ", dplyr::n_distinct(df$station),
      " | With coords: ", sum(!is.na(df$lat) & !is.na(df$lon))
    ))
  }
  
  # ---- 9) Optional outputs ---------------------------------------------------------------
  if (!missing(out_dir) && !missing(out_name)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    
    if (isTRUE(write_rds)) {
      rds <- file.path(out_dir, paste0(out_name, ".rds"))
      saveRDS(df, rds, compress = "xz")
      msg("Wrote RDS -> ", rds)
    }
    
    if (isTRUE(write_parquet)) {
      if (!requireNamespace("arrow", quietly = TRUE)) {
        stop("Package 'arrow' is required for Parquet output.")
      }
      pq <- file.path(out_dir, paste0(out_name, ".parquet"))
      arrow::write_parquet(df, pq, compression = "zstd")
      msg("Wrote Parquet -> ", pq)
    }
    
    if (isTRUE(write_csv)) {
      csv <- file.path(out_dir, paste0(out_name, ".csv"))
      readr::write_csv(df, csv)
      msg("Wrote CSV -> ", csv)
    }
  } else if (isTRUE(verbose)) {
    msg("No out_dir/out_name provided → returning tibble only.")
  }
  
  # ---- 10) Return -----------------------------------------------------------------------
  return(df)
}


# --------------------------------------------------------------------------------------------
# Function : cdmx_download_sinaica_data
#' @param base_url           SINAICA form URL ("https://sinaica.inecc.gob.mx/scica/")
#' @param years              integer vector (e.g., 2000:2023)
#' @param container          TRUE if using docker-compose Selenium service
#' @param session            optional SeleniumSession (reuse if provided)
#' @param max_attempts       retries per (smca, red, parámetro, year)
#' @param timeout_page       seconds for page load readiness
#' @param timeout_ctrl       seconds for controls to appear
#' @param timeout_modal      seconds to see the first "Aceptar" modal
#' @param timeout_csv        seconds to wait results → CSV after Buscar
#' @param timeout_dl         seconds to wait for each CSV file to download
#' @param timeout_param_ready      seconds to wait parámetro list
#' @param timeout_year_ready       seconds to wait year list
#' @param timeout_est_ready        seconds to wait station list
#' @param wd_request_timeout_ms      per-request driver timeout (if supported)
#' @param settle_first_year_sec      pause before first year of a parámetro
#' @param settle_before_csv_click_sec      pause after results before CSV click
#' @param subdir             folder under DOWNLOADS_DIR to move files to
#' @return   invisible tibble log: smca, red, parametro, year, status, file
#' @Purpose : Drive SINAICA "Descargas" reliably. Same as before, but with adaptive waits
#            for the slow CDMX group and a safer Buscar lookup.
#' @Written_on: 05/09/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
cdmx_download_sinaica_data <- function(
    base_url      = cdmx_cfg$base_url_sinaica,
    years         = cdmx_cfg$years,
    container     = TRUE,
    session       = NULL,
    max_attempts  = 5,
    timeout_page  = 5,
    timeout_ctrl  = 5,
    timeout_modal = 5,
    timeout_csv   = 5,
    timeout_dl    = 60,
    timeout_param_ready = 10,
    timeout_year_ready  = 10,
    timeout_est_ready   = 10,
    wd_request_timeout_ms       = 60000L,
    settle_first_year_sec       = 5,
    settle_before_csv_click_sec = 2,
    subdir        = "Ground_stations/Mexico/SINAICA"
) {
  
  # -- local: safer Buscar/CSV discovery (avoids throwing when missing) -------------------
  robust_find_btns <- function(session) {
    buscar <- NULL
    e1 <- try(session$find_element("css selector", "#buscIndDesc"), silent = TRUE)
    if (!inherits(e1, "try-error")) buscar <- e1 else {
      e2 <- try(
        session$find_element(
          "xpath",
          paste0("//input[( @type='button' or @type='submit') and ",
                 "normalize-space(@value)='Buscar']")
        ),
        silent = TRUE
      )
      if (!inherits(e2, "try-error")) buscar <- e2
    }
    csv_candidates <- list(
      try(session$find_element("css selector", "#descargarDesc_CSV"), silent = TRUE),
      try(session$find_element("css selector", "#btnCSV"),            silent = TRUE),
      try(session$find_element("xpath",
                               "//a[contains(normalize-space(.),'CSV')]"),
          silent = TRUE),
      try(session$find_element("xpath",
                               "//button[contains(normalize-space(.),'CSV')]"),
          silent = TRUE)
    )
    csv <- NULL
    for (e in csv_candidates) if (!inherits(e, "try-error")) { csv <- e; break }
    csv_href <- NULL
    if (!is.null(csv)) {
      csv_href <- try(
        session$execute_script(
          "return arguments[0] && arguments[0].getAttribute
           ? arguments[0].getAttribute('href') : null;",
          list(csv)
        )[[1]],
        silent = TRUE
      )
      if (inherits(csv_href, "try-error")) csv_href <- NULL
    }
    list(buscar = buscar, csv = csv, href = csv_href)
  }
  
  # -- local: sweep the top-level downloads folder for stale CSVs -------------------------
  cleanup_top_downloads <- function(dir, grace_sec = 120) {
    old <- list.files(dir, pattern = "\\.csv$", full.names = TRUE)
    if (!length(old)) return(invisible(TRUE))
    now <- Sys.time()
    for (p in old) {
      age <- try(now - file.info(p)$mtime, silent = TRUE)
      if (!inherits(age, "try-error") &&
          is.finite(as.numeric(age)) &&
          as.numeric(age, units = "secs") > grace_sec) {
        try(unlink(p), silent = TRUE)
      }
    }
    invisible(TRUE)
  }
  
  # 0) Cap the last requested year (do not exceed provided vector)
  end_year_cap <- max(years)
  
  # 1) Ensure folders exist
  downloads_root <- Sys.getenv("DOWNLOADS_DIR", here::here("data", "downloads"))
  dir.create(downloads_root, recursive = TRUE, showWarnings = FALSE)
  message("Downloads dir: ", downloads_root)
  
  # 2) Resolve subdir destination
  is_abs <- function(p) grepl("^(/|[A-Za-z]:[/\\\\])", p)
  normalize_safe <- function(p) {
    out <- try(normalizePath(p, winslash = "/", mustWork = FALSE), silent = TRUE)
    if (inherits(out, "try-error")) p else out
  }
  target_dir <- NULL
  if (!is.null(subdir)) {
    subdir_norm <- normalize_safe(subdir)
    target_dir  <- if (is_abs(subdir)) subdir_norm else file.path(downloads_root, subdir)
    dir.create(target_dir, recursive = TRUE, showWarnings = FALSE)
    message("Target subdir : ", target_dir)
  }
  
  # -- 3.1) EARLY EXIT: skip if target_dir already looks complete -------------------------
  if (!is.null(target_dir)) {
    # Count all CSVs in the target dir (non-recursive; matches how we save files)
    csvs   <- list.files(target_dir, pattern = "\\.csv$", full.names = TRUE)
    n_csv  <- length(csvs)
    
    # Heuristics: look for per-SMCA prefixes we generate in filenames
    # (robust to extra text around them; case-insensitive)
    has_cdmx     <- any(grepl("cdmx",         basename(csvs), ignore.case = TRUE))
    has_hgo      <- any(grepl("hidalgo",      basename(csvs), ignore.case = TRUE))
    has_mxst     <- any(grepl("mexico_state", basename(csvs), ignore.case = TRUE))
    has_morelos  <- any(grepl("morelos", basename(csvs), ignore.case = TRUE))
    has_puebla   <- any(grepl("puebla", basename(csvs), ignore.case = TRUE))
    has_tlaxcala <- any(grepl("tlaxcala", basename(csvs), ignore.case = TRUE))
    has_michocan <- any(grepl("michoacán", basename(csvs), ignore.case = TRUE))
    has_guerrero <- any(grepl("guerrero", basename(csvs), ignore.case = TRUE))
    
    # Condition A: absolute count threshold (>= 620 CSVs)
    # Condition B: at least one file for each state group present
    already_complete <- (n_csv >= 1000) || (has_cdmx && has_hgo && has_mxst && n_csv > 0)
    
    if (already_complete) {
      msg_dir <- target_dir
      msg_cnt <- sprintf("[ok] There are %d files downloaded%s",
                         n_csv, if (n_csv >= 1000) " (≥ 1000)" else "")
      message(sprintf(
        "\n-> Data already present on \"%s\" - Skipping the download", msg_dir
      ))
      message(msg_cnt)
      
      # Return a tiny log so callers can tell we skipped on purpose
      return(invisible(
        tibble::tibble(
          smca      = NA_character_,
          red       = NA_character_,
          parametro = NA_character_,
          year      = NA_integer_,
          status    = "skipped_preexisting",
          file      = NA_character_
        )
      ))
    }
  }
  
  
  # 3) Start or reuse Selenium (configure Firefox for silent CSV downloads)
  close_on_exit <- FALSE
  if (is.null(session)) {
    close_on_exit <- TRUE
    if (!container) {
      message("Starting local Selenium on 4445…")
      cid <- system(
        paste0(
          "docker run -d -p 4445:4444 --shm-size=2g ",
          "selenium/standalone-firefox:4.34.0-20250717"
        ),
        intern = TRUE
      )
      on.exit(try(system(sprintf("docker rm -f %s", cid), intern = TRUE),
                  silent = TRUE), add = TRUE)
      sel_host <- "localhost"; sel_port <- 4445L
    } else {
      sel_host <- "selenium";  sel_port <- 4444L
    }
    
    dl_dir_container <- if (container) "/home/seluser/Downloads" else downloads_root
    caps <- list(
      browserName = "firefox",
      "moz:firefoxOptions" = list(
        prefs = list(
          "browser.download.folderList"     = 2L,
          "browser.download.dir"            = dl_dir_container,
          "browser.download.useDownloadDir" = TRUE,
          "browser.helperApps.neverAsk.saveToDisk" = paste(
            "text/csv", "application/csv", "application/vnd.ms-excel",
            "application/octet-stream", sep = ","
          ),
          "browser.download.manager.showWhenStarting" = FALSE,
          "browser.download.alwaysOpenPanel"         = FALSE,
          "pdfjs.disabled"                           = TRUE
        )
      ),
      timeouts = list(implicit = 0L, pageLoad = 120000L, script = 60000L)
    )
    ses_args <- list(
      browser      = "firefox",
      host         = sel_host,
      port         = sel_port,
      capabilities = caps
    )
    fml <- try(names(formals(selenium::SeleniumSession$new)), silent = TRUE)
    if (!inherits(fml, "try-error")) {
      if ("request_timeout" %in% fml) {
        ses_args$request_timeout <- as.integer(wd_request_timeout_ms)
      } else if ("http_timeout_ms" %in% fml) {
        ses_args$http_timeout_ms <- as.integer(wd_request_timeout_ms)
      }
    }
    session <- do.call(selenium::SeleniumSession$new, ses_args)
  }
  if (isTRUE(close_on_exit)) on.exit(session$close(), add = TRUE)
  
  # 4) Static config
  smca_targets <- list(
    list(value = "43", text = "EDOMEX : México"),
    list(value = "40", text = "HGO : Hidalgo"),
    list(value = "61", text = "CDMX : Ciudad de México"),
    list(value = "45", text = "MOR : Morelos"),
    list(value = "62", text = "GUE : Guerrero"),
    list(value = "44", text = "MICH : Michoacán"),
    list(value = "56", text = "TLAX : Tlaxcala"),
    list(value = "49", text = "PUE : Puebla"),
    list(value = "50", text = "QRO : Querétaro")
  )

  smca_slug_map <- c(
    "EDOMEX : México"         = "mexico_state",
    "HGO : Hidalgo"           = "hidalgo",
    "CDMX : Ciudad de México" = "cmdx",
    "MOR : Morelos"           = "morelos",
    "GUE : Guerrero"          = "guerrero",
    "MICH : Michoacán"        = "michoacán",
    "TLAX : Tlaxcala"         = "tlaxcala",
    "PUE : Puebla"            = "puebla",
    "QRO : Querétaro"         = "querétaro"
  )
  
  # 5) Run and log
  log <- list()
  
  for (smca in smca_targets) {
    message("\nSMCA: ", smca$text)
    
    # -- Adaptive budgets for the slow CDMX group -----------------------------------------
    is_cdmx <- identical(smca$value, "61") || grepl("^\\s*CDMX", smca$text)
    mult    <- if (is_cdmx) 3L else 1L
    
    csv_wait_this        <- if (is_cdmx) max(timeout_csv, 45) else timeout_csv
    timeout_ctrl_sm      <- max(timeout_ctrl * mult,      if (is_cdmx) 15 else 5)
    timeout_param_sm     <- max(timeout_param_ready * mult, if (is_cdmx) 60 else 10)
    timeout_year_sm      <- max(timeout_year_ready  * mult, if (is_cdmx) 60 else 10)
    timeout_est_sm       <- max(timeout_est_ready   * mult, if (is_cdmx) 30 else 10)
    settle_after_add     <- if (is_cdmx) 30 else 1
    settle_after_param   <- if (is_cdmx) 60 else 1
    long_pause_cdmx      <- is_cdmx
    
    # Read redes once per SMCA
    sinaica_open_descargas(session, base_url, timeout_page, timeout_ctrl_sm)
    res <- sinaica_js_set_select(session, "SMCASelDesc",
                                 value = smca$value, text = smca$text)
    if (!identical(res, "ok")) stop("Failed to select SMCA: ", smca$text)
    wait_for(session, "css selector", "#redSelDesc", timeout_ctrl_sm)
    redes_df <- sinaica_wait_options(session, "redSelDesc", min_n = 1, timeout = 60)
    if (!nrow(redes_df)) {
      redes_df <- data.frame(text = "Única", value = "", stringsAsFactors = FALSE)
    }
    
    for (ri in seq_len(nrow(redes_df))) {
      red_name <- redes_df$text[ri]
      red_val  <- redes_df$value[ri]
      message("   Red: ", red_name)
      
      # Fresh page; ensure stations exist before reading parámetros
      Sys.sleep(if (is_cdmx) 6 else 4)
      sinaica_open_descargas(session, base_url, timeout_page, timeout_ctrl_sm)
      sinaica_js_set_select(session, "SMCASelDesc", value = smca$value)
      if (nzchar(red_val)) sinaica_js_set_select(session, "redSelDesc", value = red_val)
      
      wait_for(session, "css selector", "#estSelDesc", timeout_ctrl_sm)
      st_df <- sinaica_wait_options(session, "estSelDesc",
                                    min_n = 1, timeout = timeout_est_sm)
      if (!nrow(st_df)) {
        message("   [skip] No stations in this red — skipping whole red.")
        next
      }
      
      # Add all stations, then get parámetros (CDMX settles longer)
      try(session$find_element("css selector", "#delLstEstDat")$click(), silent = TRUE)
      wait_for(session, "css selector", "#addTodasEstDesc", timeout_ctrl_sm)$click()
      if (settle_after_add > 0) Sys.sleep(settle_after_add)
      
      params_df <- sinaica_wait_options(session, "paramSelDesc",
                                        min_n = 1, timeout = timeout_param_sm)
      if (!nrow(params_df)) {
        message("   [warn] Parámetros empty for this red — skipping.")
        next
      }
      
      for (pi in seq_len(nrow(params_df))) {
        par_name <- iconv(params_df$text[pi], from = "", to = "UTF-8", sub = "byte")
        par_val  <- params_df$value[pi]
        message("      Parámetro: ", par_name)
        
        ok_form <- sinaica_rehydrate_form(
          session, base_url, smca, red_val, par_val,
          timeout_page, timeout_ctrl_sm, timeout_est_sm,
          long_pause = long_pause_cdmx
        )
        if (!isTRUE(ok_form)) {
          message("      [skip] Skip parámetro due to no stations.")
          next
        }
        if (settle_after_param > 0) Sys.sleep(settle_after_param)
        
        # Years available for this parámetro/red/SMCA
        years_df <- sinaica_wait_years_ready(
          session, par_val, timeout = timeout_year_sm
        )
        if (!nrow(years_df)) {
          message("      -> Years empty; hard reload and retry…")
          ok_form <- sinaica_rehydrate_form(
            session, base_url, smca, red_val, par_val,
            timeout_page, timeout_ctrl_sm, timeout_est_sm,
            long_pause = TRUE
          )
          if (!isTRUE(ok_form)) next
          if (settle_after_param > 0) Sys.sleep(settle_after_param)
          years_df <- sinaica_wait_years_ready(session, par_val,
                                               timeout = timeout_year_sm)
        }
        avail_years <- sort(unique(suppressWarnings(as.integer(years_df$value))))
        avail_years <- avail_years[is.finite(avail_years)]
        if (!length(avail_years)) {
          message("      [warn] No available years listed — skipping parámetro.")
          next
        }
        
        # Respect requested range and the availability
        min_req <- min(as.integer(years))
        max_req <- max(as.integer(years))
        end_cap <- min(end_year_cap, max_req, max(avail_years))
        years_iter <- avail_years[avail_years >= min_req & avail_years <= end_cap]
        if (!length(years_iter)) years_iter <- avail_years[avail_years <= end_cap]
        if (!length(years_iter)) {
          message("      [warn] No matching years after cap — skipping parámetro.")
          next
        }
        message(sprintf("         -> Years available here: %s",
                        paste(years_iter, collapse = ", ")))
        
        # Year loop
        for (yr in years_iter) {
          attempt <- 0L
          repeat {
            attempt <- attempt + 1L
            message(sprintf("         Año %d (attempt %d/%d)…",
                            yr, attempt, max_attempts))
            
            newest_path <- NA_character_
            before <- list.files(downloads_root, pattern = "\\.csv$", full.names = TRUE)
            
            # Fast path: if results remain visible, skip re-hydration entirely.
            goto_download <- FALSE
            if (attempt > 1L) {
              fast <- sinaica_quick_csv_download(
                session, downloads_root, before,
                settle_sec = settle_before_csv_click_sec,
                timeout_dl_quick = min(25, timeout_dl)
              )
              if (!is.null(fast)) { src <- fast; goto_download <- TRUE }
            }
            
            res_try <- try({
              if (!isTRUE(goto_download)) {
                # Clean slate to avoid sticky UI state (CDMX: allow long settle)
                sinaica_rehydrate_form(
                  session, base_url, smca, red_val, par_val,
                  timeout_page, timeout_ctrl_sm, timeout_est_sm,
                  long_pause = long_pause_cdmx
                )
                
                # Select the target year robustly
                if (yr == min(years_iter) && settle_first_year_sec > 0) {
                  Sys.sleep(settle_first_year_sec)  # small settle for first year
                }
                sinaica_set_year_robust(
                  session, yr, par_val, timeout_year_ready = timeout_year_sm
                )
                
                # Buscar → (modal) → decide CSV vs. nodata
                btns <- robust_find_btns(session)
                if (is.null(btns$buscar)) {
                  try(
                    wait_for(session, "css selector", "#buscIndDesc",
                             timeout = max(timeout_ctrl_sm, 45)),
                    silent = TRUE
                  )
                  btns <- robust_find_btns(session)
                }
                if (is.null(btns$buscar)) stop("Buscar control not present.")
                btns$buscar$click()
                
                res <- sinaica_wait_csv_or_nodata(session, timeout = csv_wait_this)
                if (identical(res$type, "nodata")) {
                  message("            -> No hay datos — skipping this year quickly.")
                  log[[length(log) + 1L]] <- tibble::tibble(
                    smca      = smca$text,
                    red       = red_name,
                    parametro = par_name,
                    year      = yr,
                    status    = "nodata",
                    file      = NA_character_
                  )
                  break
                }
                if (identical(res$type, "none")) {
                  stop("Transient: CSV/modal not ready yet.")
                }
                
                # Otherwise we have a CSV button → click → re-click loop until file
                if (settle_before_csv_click_sec > 0)
                  Sys.sleep(settle_before_csv_click_sec)
                sinaica_click_el(session, res$btn)
                
                src <- sinaica_download_with_reclick(
                  session,
                  downloads_root = downloads_root,
                  before         = before,
                  timeout_total  = min(timeout_dl, if (is_cdmx) 90 else 75),
                  click_every    = if (is_cdmx) 5 else 4
                )
              }
              
              # Rename with conflict-proof informative name
              smca_slug <- smca_slug_map[[smca$text]] %||% sinaica_slugify(smca$text)
              red_slug  <- sinaica_slugify(red_name)
              par_slug  <- sinaica_slugify(par_name)
              new_base  <- sprintf("%s__%s__%s__%d.csv",
                                   smca_slug, red_slug, par_slug, yr)
              dest0 <- if (!is.null(target_dir)) {
                file.path(target_dir, new_base)
              } else {
                file.path(dirname(src), new_base)
              }
              dest <- sinaica_next_nonconflicting(dest0)
              ok_mv <- try(file.rename(src, dest), silent = TRUE)
              if (inherits(ok_mv, "try-error") || !isTRUE(ok_mv)) {
                file.copy(src, dest, overwrite = TRUE); unlink(src)
              }
              newest_path <- dest
              message("            [ok] ", basename(newest_path))
            }, silent = TRUE)
            
            # Always keep the top-level downloads tidy (ignore errors).
            try(cleanup_top_downloads(downloads_root, grace_sec = 60), silent = TRUE)
            
            if (!inherits(res_try, "try-error")) {
              log[[length(log) + 1L]] <- tibble::tibble(
                smca      = smca$text,
                red       = red_name,
                parametro = par_name,
                year      = yr,
                status    = "ok",
                file      = newest_path
              )
              break
            } else if (attempt < max_attempts) {
              back <- min(45, 6 ^ attempt)
              message(sprintf("            [warn] Failed; backoff %ds, retrying…", back))
              Sys.sleep(back)
            } else {
              message("            [error] Failed after max attempts.")
              log[[length(log) + 1L]] <- tibble::tibble(
                smca      = smca$text,
                red       = red_name,
                parametro = par_name,
                year      = yr,
                status    = "failed",
                file      = NA_character_
              )
              # Leave page fresh for next parámetro
              sinaica_rehydrate_form(
                session, base_url, smca, red_val, par_val,
                timeout_page, timeout_ctrl_sm, timeout_est_sm, long_pause = TRUE
              )
              break
            }
          } # repeat
        }   # years
      }     # parámetros
    }       # redes
  }         # smca
  
  # Final pass: sweep anything older than 5 minutes in the top-level downloads dir
  try(cleanup_top_downloads(downloads_root, grace_sec = 300), silent = TRUE)
  
  # -- Final targeted sweep --------------------------------------------------------------
  # If we renamed/moved files to a subdir, prune the original SINAICA CSVs that the
  # browser left in the top-level downloads folder. Be *very* specific: only delete
  # CSVs whose basename contains BOTH "Datos" and "SINAICA".
  if (!is.null(subdir)) {
    try({
      leftovers <- list.files(
        downloads_root, pattern = "\\.csv$", full.names = TRUE
      )
      if (length(leftovers)) {
        base <- basename(leftovers)
        sel  <- grepl("Datos",  base, ignore.case = TRUE) &
          grepl("SINAICA", base, ignore.case = TRUE)
        to_rm <- leftovers[sel]
        if (length(to_rm)) unlink(to_rm, recursive = FALSE, force = TRUE)
      }
    }, silent = TRUE)
  }
  
  invisible(dplyr::bind_rows(log))
}


# ============================================================================================
# Function: cdmx_download_remaining_raw_sinaica
#' @param base_url           SINAICA base URL (e.g., cdmx_cfg$base_url_sinaica)
#' @param subdir_existing    dir with existing validated CSVs (to check missing 2023)
#' @param out_subdir_raw     dir to save new raw downloads (separate from validated)
#' @param container          TRUE if using docker-compose Selenium service
#' @param session            optional SeleniumSession (reuse if provided)
#' @param year_check         integer year to pull as raw (default 2023)
#' @param max_attempts       retries per (station, parameter)
#' @param timeout_page       seconds for base page ready
#' @param timeout_ctrl       seconds for controls to appear
#' @param timeout_descarga   seconds to wait “Descarga Datos” after “Actualizar”
#' @param timeout_dl         seconds to wait for each file to land in downloads
#' @param wd_request_timeout_ms   per-request driver timeout (if supported)
#' @param settle_after_station_sec   pause after picking a station
#' @param settle_after_param_sec     pause after picking a parameter
#' @return invisible tibble log: smca, red, station, parametro, year, status, file
#' @Purpose: (1) Detect which SMCA/state slugs lack `year_check` in validated folder.
#           (2) On “Módulos ▸ Datos crudos”, loop networks/stations in those states and
#               download hourly raw files for every available parameter in 2023.
#' @Notes : Requires the raw helpers:
#          - sinaica_raw_open_datos_crudos(), sinaica_raw_list_networks_and_stations(),
#            sinaica_raw_select_station(), sinaica_raw_list_parametros(),
#            sinaica_raw_select_parametro(), sinaica_raw_set_datobase_hourly(),
#            sinaica_raw_set_fecha_inicio(), sinaica_raw_set_rango_best(),
#            sinaica_raw_click_actualizar(), sinaica_raw_wait_descarga_ready(),
#            sinaica_raw_click_descarga()
#          Also uses: wait_ready(), wait_for(), wait_for_new_download(),
#                      sinaica_slugify(), sinaica_next_nonconflicting()
#' @Written_on: 12/10/2025
#' @Written_by: Marcos Paulo
# ============================================================================================
cdmx_download_remaining_raw_sinaica <- function(
    base_url        = cdmx_cfg$base_url_sinaica,
    subdir_existing = here::here(cdmx_cfg$dl_dir, "Ground_stations"),
    out_subdir_raw  = here::here(cdmx_cfg$dl_dir, "Ground_stations_raw_missing_data"),
    container       = TRUE,
    session         = NULL,
    year_check      = 2023L,
    max_attempts    = 3L,
    timeout_page    = 10,
    timeout_ctrl    = 10,
    timeout_descarga = 60,
    timeout_dl      = 90,
    wd_request_timeout_ms = 60000L,
    settle_after_station_sec = 0.5,
    settle_after_param_sec   = 0.5
) {
  
  # -- Standard SMCA -> slug mapping (keep in sync with validated pipeline) -------------
  smca_slug_map <- c(
    "EDOMEX : México"         = "mexico_state",
    "HGO : Hidalgo"           = "hidalgo",
    "CDMX : Ciudad de México" = "cmdx",
    "MOR : Morelos"           = "morelos",
    "GUE : Guerrero"          = "guerrero",
    "MICH : Michoacán"        = "michoacán",
    "TLAX : Tlaxcala"         = "tlaxcala",
    "PUE : Puebla"            = "puebla",
    "QRO : Querétaro"         = "querétaro"
  )
  target_smca_slugs <- unique(unname(smca_slug_map))
  
  # -- 1) Inspect validated folder to see which SMCA slugs miss `year_check` --------------
  if (!dir.exists(subdir_existing)) {
    stop("Validated folder not found: ", subdir_existing)
  }
  files <- list.files(subdir_existing, pattern = "\\.csv$", full.names = FALSE)
  base  <- sub("\\.csv$", "", basename(files))
  toks  <- strsplit(base, "__", fixed = TRUE)
  
  smca_slug <- vapply(toks, function(x) x[1] %||% NA_character_, character(1))
  yr        <- suppressWarnings(
    as.integer(vapply(toks, function(x) tail(x, 1) %||% NA_character_,
                      character(1)))
  )
  
  seen <- data.frame(slug = smca_slug, year = yr, stringsAsFactors = FALSE)
  seen <- seen[!is.na(seen$slug) & !is.na(seen$year), , drop = FALSE]
  
  have_yr <- unique(seen$slug[seen$year == as.integer(year_check)])
  needed  <- setdiff(target_smca_slugs, have_yr)
  
  if (!length(needed)) {
    message("[ok] All SMCA slugs already have validated data for ", year_check, ".")
    return(invisible(
      tibble::tibble(
        smca      = character(0),
        red       = character(0),
        station   = character(0),
        parametro = character(0),
        year      = integer(0),
        status    = character(0),
        file      = character(0)
      )
    ))
  }
  
  message("Missing ", year_check, " for slugs: ", paste(needed, collapse = ", "))
  
  # -- 2) Prepare output dirs and Selenium session ----------------------------------------
  downloads_root <- Sys.getenv("DOWNLOADS_DIR", here::here("data", "downloads"))
  dir.create(downloads_root, recursive = TRUE, showWarnings = FALSE)
  dir.create(out_subdir_raw, recursive = TRUE, showWarnings = FALSE)
  message("Top-level downloads: ", downloads_root)
  message("Raw output dir     : ", out_subdir_raw)
  
  close_on_exit <- FALSE
  if (is.null(session)) {
    close_on_exit <- TRUE
    if (!container) {
      message("Starting local Selenium on 4445…")
      cid <- system(
        paste0(
          "docker run -d -p 4445:4444 --shm-size=2g ",
          "selenium/standalone-firefox:4.34.0-20250717"
        ),
        intern = TRUE
      )
      on.exit(try(system(sprintf("docker rm -f %s", cid), intern = TRUE),
                  silent = TRUE), add = TRUE)
      sel_host <- "localhost"; sel_port <- 4445L
    } else {
      sel_host <- "selenium";  sel_port <- 4444L
    }
    
    dl_dir_container <- if (container) "/home/seluser/Downloads" else downloads_root
    caps <- list(
      browserName = "firefox",
      "moz:firefoxOptions" = list(
        prefs = list(
          "browser.download.folderList"     = 2L,
          "browser.download.dir"            = dl_dir_container,
          "browser.download.useDownloadDir" = TRUE,
          "browser.helperApps.neverAsk.saveToDisk" = paste(
            "text/csv", "application/csv", "application/vnd.ms-excel",
            "application/octet-stream", sep = ","
          ),
          "browser.download.manager.showWhenStarting" = FALSE,
          "browser.download.alwaysOpenPanel"         = FALSE,
          "pdfjs.disabled"                           = TRUE
        )
      ),
      timeouts = list(implicit = 0L, pageLoad = 120000L, script = 60000L)
    )
    ses_args <- list(
      browser      = "firefox",
      host         = sel_host,
      port         = sel_port,
      capabilities = caps
    )
    fml <- try(names(formals(selenium::SeleniumSession$new)), silent = TRUE)
    if (!inherits(fml, "try-error")) {
      if ("request_timeout" %in% fml) {
        ses_args$request_timeout <- as.integer(wd_request_timeout_ms)
      } else if ("http_timeout_ms" %in% fml) {
        ses_args$http_timeout_ms <- as.integer(wd_request_timeout_ms)
      }
    }
    session <- do.call(selenium::SeleniumSession$new, ses_args)
  }
  if (isTRUE(close_on_exit)) on.exit(session$close(), add = TRUE)
  
  # -- 3) Open raw module and read the (red, station, state) index ------------------------
  sinaica_raw_open_datos_crudos(session, base_url, timeout_page, timeout_ctrl)
  idx <- sinaica_raw_list_networks_and_stations(session)
  
  # Enrich with state from the open menu via one DOM pass
  state_json <- session$execute_script(
    "
    function norm(s){return (s||'').toString().replace(/\\s+/g,' ').trim();}
    function slug(s){
      s=(s||'').toString().normalize('NFD').replace(/\\p{Diacritic}/gu,'');
      s=s.replace(/[^A-Za-z0-9]+/g,'_').replace(/^_+|_+$/g,'').toLowerCase();
      return s.replace(/_+/g,'_');
    }
    function firstCapsIx(tokens){
      for(var i=0;i<tokens.length;i++){
        if(/^[A-ZÁÉÍÓÚÜÑ]{2,4}$/.test(tokens[i])) return i;
      }
      return -1;
    }
    var btn=document.querySelector(\"button[data-id='estacion']\");
    if(!btn) return '[]';
    var root=btn.closest('.bootstrap-select'); if(!root) return '[]';
    var ul=root.querySelector('ul.dropdown-menu.inner'); if(!ul) return '[]';
    var lis=ul.querySelectorAll('li');
    var out=[], curRed=null;
    for(var i=0;i<lis.length;i++){
      var li=lis[i];
      if(li.classList.contains('dropdown-header')){
        var ht=li.querySelector('.text');
        var txt=ht?ht.textContent:li.textContent;
        var p=txt.indexOf(':'); if(p>=0) txt=txt.slice(p+1);
        curRed=norm(txt);
      } else if(li.classList.contains('divider')){
        continue;
      } else {
        var a=li.querySelector('a');
        if(!a) continue;
        var stSpan=a.querySelector('.text');
        var stTxt=norm(stSpan?stSpan.textContent:a.textContent);
        var dt=norm(a.getAttribute('data-tokens')||'');
        var tokens=dt.split(/\\s+/);
        var j=firstCapsIx(tokens);
        var state= (j>0? tokens.slice(0,j).join(' ') : '');
        out.push([curRed, stTxt, state, slug(state)]);
      }
    }
    return JSON.stringify(out);
    "
  )[[1]]
  enrich <- try(jsonlite::fromJSON(state_json), silent = TRUE)
  if (!inherits(enrich, "try-error") && length(enrich)) {
    e <- as.data.frame(enrich, stringsAsFactors = FALSE)
    names(e) <- c("red_text", "station_text", "state_text", "state_slug")
    idx <- merge(
      idx, e, by = c("red_text", "station_text"), all.x = TRUE, sort = FALSE
    )
  } else {
    idx$state_text <- NA_character_
    idx$state_slug <- NA_character_
  }
  
  # Keep only target SMCA/state slugs
  need_set <- unique(needed)
  idx_need <- idx[!is.na(idx$state_slug) & idx$state_slug %in% need_set, ,
                  drop = FALSE]
  if (!nrow(idx_need)) {
    message("[warn] Could not match any station rows to missing states: ",
            paste(need_set, collapse = ", "))
    return(invisible(
      tibble::tibble(
        smca      = character(0),
        red       = character(0),
        station   = character(0),
        parametro = character(0),
        year      = integer(0),
        status    = character(0),
        file      = character(0)
      )
    ))
  }
  
  # -- 4) Main loop: for each (network, station) in missing states, pull all params -------
  log <- list()
  
  # Rename/move into 5-part schema
  save_download <- function(src, smca_slug, red_slug, par_slug, station_slug) {
    base_out <- sprintf("%s__%s__%s__%s__%d.xls",
                        smca_slug, red_slug, par_slug, station_slug, year_check)
    dest0 <- file.path(out_subdir_raw, base_out)
    dest  <- sinaica_next_nonconflicting(dest0)
    ok_mv <- try(file.rename(src, dest), silent = TRUE)
    if (inherits(ok_mv, "try-error") || !isTRUE(ok_mv)) {
      file.copy(src, dest, overwrite = TRUE); unlink(src)
    }
    dest
  }
  norm_state_slug <- function(s) {
    gsub("_+", "_", tolower(iconv(s, "", "ASCII//TRANSLIT")))
  }
  
  for (i in seq_len(nrow(idx_need))) {
    red_text     <- idx_need$red_text[i]
    red_slug     <- idx_need$red_slug[i]
    station_text <- idx_need$station_text[i]
    station_slug <- idx_need$station_slug[i]
    state_slug   <- norm_state_slug(idx_need$state_slug[i])
    smca_slug_final <- state_slug
    
    message(sprintf("\nRed: %s  |  Estación: %s  |  Estado: %s",
                    red_text, station_text, state_slug))
    
    # Select station
    ok_sel <- FALSE
    for (att in seq_len(max_attempts)) {
      ok_sel <- sinaica_raw_select_station(session, red_slug, station_text)
      if (ok_sel) break
      Sys.sleep(0.5)
    }
    if (!ok_sel) {
      message("   [error] Could not select station, skipping.")
      next
    }
    if (settle_after_station_sec > 0) Sys.sleep(settle_after_station_sec)
    
    # Parameters for this station
    params <- sinaica_raw_list_parametros(session)
    if (!length(params)) {
      message("   [warn] No parameters listed for this station, skipping.")
      next
    }
    
    for (pname in params) {
      par_slug <- sinaica_slugify(pname)
      message("   Param: ", pname)
      
      attempt <- 0L
      repeat {
        attempt <- attempt + 1L
        newest_path <- NA_character_
        
        res_try <- try({
          # Select parameter
          if (!sinaica_raw_select_parametro(session, pname)) {
            stop("Could not select parameter.")
          }
          if (settle_after_param_sec > 0) Sys.sleep(settle_after_param_sec)
          
          # Dato base → hourly
          db <- sinaica_raw_set_datobase_hourly(session)
          if (identical(db, "none")) {
            message("      -> No 'Dato base' options; skipping parameter.")
            log[[length(log) + 1L]] <- tibble::tibble(
              smca      = smca_slug_final,
              red       = red_text,
              station   = station_text,
              parametro = pname,
              year      = year_check,
              status    = "nodatabase",
              file      = NA_character_
            )
            break
          }
          
          # Date & range
          sinaica_raw_set_fecha_inicio(session, sprintf("%d-01-01", year_check))
          sinaica_raw_set_rango_best(session)
          
          # Update → wait → download
          sinaica_raw_click_actualizar(session)
          Sys.sleep(2)
          ok_ready <- sinaica_raw_wait_descarga_ready(session, timeout_descarga)
          if (!ok_ready) stop("'Descarga Datos' did not appear in time.")
          
          before <- list.files(downloads_root, pattern = "\\.xls$", full.names = TRUE)
          if (!sinaica_raw_click_descarga(session)) {
            stop("Could not click 'Descarga Datos'.")
          }
          Sys.sleep(2)
          src <- wait_for_new_download(
            dir       = downloads_root,
            before    = before,
            pattern   = "\\.xls$",
            quiet_sec = 2,
            timeout   = timeout_dl
          )
          
          newest_path <- save_download(
            src, smca_slug_final, red_slug, par_slug, station_slug
          )
          message("      [ok] ", basename(newest_path))
        }, silent = TRUE)
        
        if (!inherits(res_try, "try-error")) {
          log[[length(log) + 1L]] <- tibble::tibble(
            smca      = smca_slug_final,
            red       = red_text,
            station   = station_text,
            parametro = pname,
            year      = year_check,
            status    = "ok",
            file      = newest_path
          )
          break
        } else if (attempt < max_attempts) {
          back <- min(45, 3 ^ attempt)
          message(sprintf("      [warn] Failed attempt %d — backoff %ds, retrying…",
                          attempt, back))
          Sys.sleep(back)
        } else {
          # ----------------------- LAST-TRY with doubled budgets -----------------------
          message("      Last-try: hard reload with doubled timeouts…")
          last_try <- try({
            # Re-open the module with doubled page/control timeouts
            sinaica_raw_open_datos_crudos(session, base_url,
                                          timeout_page * 2, timeout_ctrl * 2)
            # Re-select the same station
            ok2 <- sinaica_raw_select_station(session, red_slug, station_text)
            if (!ok2) stop("Station reselection failed.")
            if (settle_after_station_sec > 0)
              Sys.sleep(settle_after_station_sec * 2)
            
            # Re-list and ensure the same parameter is present
            params2 <- sinaica_raw_list_parametros(session)
            if (!length(params2) || !(pname %in% params2)) {
              stop("Parameter not listed after reload.")
            }
            if (!sinaica_raw_select_parametro(session, pname)) {
              stop("Parameter selection failed after reload.")
            }
            if (settle_after_param_sec > 0)
              Sys.sleep(settle_after_param_sec * 2)
            
            # Dato base hourly again (abort if not available)
            db2 <- sinaica_raw_set_datobase_hourly(session)
            if (identical(db2, "none")) stop("No 'Dato base' after reload.")
            
            # Set date & broader range, then Update
            sinaica_raw_set_fecha_inicio(session, sprintf("%d-01-01", year_check))
            sinaica_raw_set_rango_best(session)
            sinaica_raw_click_actualizar(session)
            Sys.sleep(4)
            
            # Wait longer for "Descarga Datos"
            ok_ready2 <- sinaica_raw_wait_descarga_ready(
              session, timeout_descarga * 2
            )
            if (!ok_ready2) stop("'Descarga Datos' not ready (last-try).")
            
            # Download with doubled timeout
            before2 <- list.files(downloads_root, pattern = "\\.xls$",
                                  full.names = TRUE)
            if (!sinaica_raw_click_descarga(session)) {
              stop("Click 'Descarga Datos' failed (last-try).")
            }
            Sys.sleep(3)
            src2 <- wait_for_new_download(
              dir       = downloads_root,
              before    = before2,
              pattern   = "\\.xls$",
              quiet_sec = 3,
              timeout   = timeout_dl * 2
            )
            
            newest_path2 <- save_download(
              src2, smca_slug_final, red_slug, par_slug, station_slug
            )
            message("      [ok] (last-try) ", basename(newest_path2))
            newest_path2
          }, silent = TRUE)
          
          if (!inherits(last_try, "try-error")) {
            log[[length(log) + 1L]] <- tibble::tibble(
              smca      = smca_slug_final,
              red       = red_text,
              station   = station_text,
              parametro = pname,
              year      = year_check,
              status    = "ok_lasttry",
              file      = as.character(last_try)
            )
          } else {
            message("      [error] Failed after last-try reload.")
            log[[length(log) + 1L]] <- tibble::tibble(
              smca      = smca_slug_final,
              red       = red_text,
              station   = station_text,
              parametro = pname,
              year      = year_check,
              status    = "failed_lasttry",
              file      = NA_character_
            )
          }
          break
        }
      } # repeat attempts
    }   # parameters
  }     # stations
  
  invisible(dplyr::bind_rows(log))
}


# --------------------------------------------------------------------------------------------
# Function: cdmx_download_inegi_census_2020_ampliado
#' @param areas                 character; which areas to fetch
#' @param base_url              catalog page (for Referer header/log only)
#' @param out_dir               directory to save ZIPs
#' @param overwrite             re-download if file exists (default FALSE)
#' @param retries               max HTTP retries (default 5)
#' @param quiet                 suppress progress messages (default FALSE)
#' @return     tibble(area, file_path, bytes, status)
#' @Purpose   : Download the CSV ZIPs for CA (cuestionario ampliado) directly.
#' @Written_on: 08/07/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
cdmx_download_census_data <- function(
    areas     = c("Ciudad de México", "Hidalgo", "México"),
    base_url  = cdmx_cfg$base_url_census,
    out_dir   = cdmx_cfg$dl_out,
    overwrite = FALSE,
    retries   = 5,
    quiet     = FALSE
) {
  links <- inegi_census_2020_ampliado_links()
  # Validate requested areas
  bad <- setdiff(areas, links$area)
  if (length(bad)) {
    stop("Unknown area(s): ", paste(bad, collapse = ", "),
         ". Allowed: ", paste(links$area, collapse = ", "))
  }
  
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  # Map areas → rows we need
  need <- links[match(areas, links$area), , drop = FALSE]
  
  res <- lapply(seq_len(nrow(need)), function(i) {
    area <- need$area[i]
    url  <- need$href[i]
    dst  <- file.path(out_dir, need$filename[i])
    
    if (file.exists(dst) && !overwrite) {
      if (!quiet) message("-> ", area, ": already present (skip).")
      bytes <- suppressWarnings(file.size(dst))
      return(tibble::tibble(
        area      = area,
        file_path = normalizePath(dst),
        bytes     = bytes,
        status    = "cached"
      ))
    }
    
    if (!quiet) message(area, ": downloading CSV ZIP…")
    got <- .http_retry_get_zip(url, dst, retries = retries,
                               quiet = quiet, referer = base_url)
    
    if (got$code != 200L || is.na(got$bytes) || got$bytes < 1e6) {
      # Treat <1MB as failure for these archives
      if (file.exists(dst)) unlink(dst)
      status <- if (got$code != 200L) paste0("http_", got$code) else "too_small"
      if (!quiet) message("[warn] ", area, ": failed (", status, ").")
      return(tibble::tibble(
        area      = area,
        file_path = NA_character_,
        bytes     = NA_real_,
        status    = status
      ))
    }
    
    if (!quiet) {
      pretty <- format(structure(got$bytes, class = "object_size"))
      message("[ok] ", area, ": ", basename(dst), " (", pretty, ")")
    }
    
    tibble::tibble(
      area      = area,
      file_path = normalizePath(dst),
      bytes     = got$bytes,
      status    = "ok"
    )
  })
  
  dplyr::bind_rows(res)
}

# ============================================================================================
#  CDMX-specific functions for processing data - helpers
# ============================================================================================

# ----------------------------------------------------------------------------------------
# Function: .read_xls_xml
#
#' @param path Character path to a SpreadsheetML `.xls` export from SINAICA.
#' @return Data frame of parsed character columns, or NULL if `XML` is missing or empty.
#' @details Parses XML-backed `.xls` downloads via `XML::htmlParse()` and promotes row 1
#   as column headers while dropping blank spacer rows lacking date or value fields.
# ----------------------------------------------------------------------------------------
.read_xls_xml <- function(path) {
  if (!requireNamespace("XML", quietly = TRUE)) {
    warning("Package 'XML' is required for .xls parsing.")
    return(NULL)
  }
  
  # 1. Fast parse (treat as HTML for speed/lenience)
  doc <- XML::htmlParse(path)
  ns  <- c(ss = "urn:schemas-microsoft-com:office:spreadsheet")
  
  # 2. Extract rows directly
  # We grab all rows. xmlToDataFrame will initially treat them all as data.
  nodes <- XML::getNodeSet(doc, "//table/row", namespaces = ns)
  
  if (length(nodes) == 0) return(NULL)
  
  # 3. Convert to Matrix/DF (All strings at this point)
  # stringsAsFactors = FALSE is crucial
  nodes <- nodes[-2]
  df <- XML::xmlToDataFrame(nodes, stringsAsFactors = FALSE)
  
  # 4. Handle Headers (User logic: Row 1 is header)
  # We promote the first row to column names
  if (nrow(df) > 0) {
    names(df) <- as.character(df[1, ])
    df <- df[-1, , drop = FALSE]
  }
  
  # 5. Clean "Empty" rows (User logic: Row 2 was empty)
  # Instead of hardcoding removal of row 2 (which might vary by file),
  # we filter out rows where key columns are empty or NA.
  # We look for 'Fecha' or 'Date' or 'Valor' to ensure it's a data row.
  
  # Identify key columns loosely
  col_fecha <- grep("Fecha|Date", names(df), ignore.case = TRUE, value = TRUE)[1]
  col_val   <- grep("Valor|Value", names(df), ignore.case = TRUE, value = TRUE)[1]
  
  if (!is.na(col_fecha) && !is.na(col_val)) {
    df <- df[nzchar(trimws(df[[col_fecha]])) & nzchar(trimws(df[[col_val]])), ]
  }
  
  return(df)
}


# ----------------------------------------------------------------------------------------
# Function: .prepare_station_lookup
#
#' @param stations_sf `sf` POINT table of filtered Mexico City metropolitan stations.
#' @return Data frame with `lookup_key` (`<state>__<station>`), `code`, and
#   `station_name_official`, or NULL when `stations_sf` is NULL.
#' @details Standardizes entity abbreviations and ASCII-transliterated station slugs so
#   primary SINAICA CSV headers can be matched jointly by state, code, and name.
# ----------------------------------------------------------------------------------------
.prepare_station_lookup <- function(stations_sf) {
  if (is.null(stations_sf)) return(NULL)
  
  if (!requireNamespace("stringi", quietly = TRUE)) {
    stop("Package 'stringi' is required for station name matching.")
  }
  
  smca_map <- c(
    "EDOMEX"   = "mexico_state",
    "HGO"      = "hidalgo",
    "CDMX"     = "cdmx",
    "MOR"      = "morelos",
    "GUE"      = "guerrero",
    "MICH"     = "michoacan",
    "TLAX"     = "tlaxcala",
    "PUE"      = "puebla",
    "QRO"      = "queretaro"
  )
  
  lookup <- stations_sf |>
    dplyr::mutate(
      entity_clean = trimws(as.character(entity)),
      smca_slug = dplyr::recode(entity_clean, !!!smca_map, .default = NA_character_),
      st_slug = station,
      st_slug = gsub(" ", "_", st_slug),
      st_slug = gsub("\\.", "", st_slug),
      st_slug = tolower(st_slug),
      st_slug = stringi::stri_trans_general(st_slug, id = "Latin-ASCII"),
      lookup_key = paste0(smca_slug, "__", st_slug)
    ) |>
    dplyr::filter(!is.na(smca_slug)) |>
    dplyr::select(lookup_key, code, station_name_official = station) |>
    sf::st_drop_geometry() |>
    dplyr::distinct(lookup_key, .keep_all = TRUE)

  return(lookup)
}


# ----------------------------------------------------------------------------------------
# Helper: .cdmx_station_columns
#
#' @param columns        character; headers of one primary CSV.
#' @param file_name      string; that CSV's file name, which opens with its state
#                        ("hidalgo__...", "cmdx__..." for Mexico City).
#' @param station_lookup data.frame from .prepare_station_lookup(): lookup_key
#                        ("<state>__<station>"), code and station_name_official.
#
#' @return data.frame with one row per station column ("CODE : Name"): column, state,
#          code, name and accepted (logical).
#
#' @details
#   SINAICA station codes are unique only within a monitoring network, and one state's
#   download holds all its networks. A column is accepted only when the file's state,
#   code, and normalized name (`normalize_station()`) jointly match a buffer catalogue
#   station; matching by code alone collides with stations from other networks (e.g.,
#   COR, PGO, TEC).
#
#' @Written_on : November 2026
#' @Written_by : Marcos Paulo
# ----------------------------------------------------------------------------------------
.cdmx_station_columns <- function(columns, file_name, station_lookup) {
  columns <- columns[grepl(":", columns, fixed = TRUE)]
  state <- tolower(stringi::stri_trans_general(sub("__.*$", "", file_name), "Latin-ASCII"))
  state <- sub("^cmdx$", "cdmx", state)  # Mexico City's downloads are named "cmdx__"
  code  <- trimws(sub(":.*$", "", columns))
  name  <- trimws(sub("^[^:]*:", "", columns))
  known <- paste(sub("__.*$", "", station_lookup$lookup_key), station_lookup$code,
                 normalize_station(station_lookup$station_name_official))
  data.frame(column = columns, state = state, code = code, name = name,
             accepted = paste(state, code, normalize_station(name)) %in% known)
}


# ----------------------------------------------------------------------------------------
# Function: .cdmx_guess_parameter
#
#' @param path Character path to a SINAICA CSV or spreadsheet download.
#' @return Standardized pollutant label (`"PM10"`, `"PM2.5"`, `"NO2"`, `"SO2"`, `"O3"`,
#   `"CO"`), or `NA_character_` if no known token matches the filename.
#' @details Infers the pollutant parameter from lower-cased filename patterns used by
#   SINAICA validated CSV and raw spreadsheet exports.
# ----------------------------------------------------------------------------------------
.cdmx_guess_parameter <- function(path) {
  name <- tolower(basename(path))
  patterns <- c(PM10 = "pm10|particulas_menores_a_10",
    `PM2.5` = "pm2_5|pm2[.]5|particulas_menores_a_2_5",
    NO2 = "dioxido_de_nitrogeno|__no2__", SO2 = "dioxido_de_azufre|__so2__",
    O3 = "ozono|__o3__", CO = "monoxido.*carbono|__co__")
  matches <- names(patterns)[vapply(patterns, grepl, logical(1), x = name)]
  if (length(matches)) matches[1] else NA_character_
}

# ----------------------------------------------------------------------------------------
# Function: .cdmx_read_primary_csv
#
#' @param path Character path to a SINAICA validated CSV download.
#' @return Character-typed tibble with non-breaking spaces trimmed and dash placeholders
#   converted to `NA_character_`.
#' @details Reads Latin-1 primary SINAICA CSVs as raw strings so downstream parsing
#   controls numeric coercion, missing markers, and station-column validation explicitly.
# ----------------------------------------------------------------------------------------
.cdmx_read_primary_csv <- function(path) {
  data <- readr::read_csv(path, locale = readr::locale(encoding = "Latin1"),
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE)
  names(data) <- trimws(gsub("\u00a0", " ", names(data), fixed = TRUE))
  data[] <- lapply(data, function(x) {
    x <- trimws(gsub("\u00a0", " ", x, fixed = TRUE))
    x[!is.na(x) & (x == "" | grepl("^[-\\s]+$", x, perl = TRUE))] <- NA_character_
    x
  })
  data
}

# ----------------------------------------------------------------------------------------
# Function: .cdmx_source_files
#
#' @param csvs         Character vector of validated SINAICA CSV paths.
#' @param spreadsheets Character vector of raw SINAICA XLSX/XLS paths.
#' @return Data frame with stable `source_id`, relative `source_file`, SHA-256 hash,
#   provider metadata, and `source_status` (`"validated"` or `"raw_unvalidated"`).
#' @details Hashes each input file and builds deterministic per-file identifiers attached
#   to station readings and written to the CDMX source manifest.
# ----------------------------------------------------------------------------------------
.cdmx_source_files <- function(csvs, spreadsheets) {
  paths <- c(csvs, spreadsheets)
  status <- c(rep("validated", length(csvs)), rep("raw_unvalidated", length(spreadsheets)))
  hashes <- vapply(paths, digest::digest, character(1), file = TRUE, algo = "sha256")
  relative <- ifelse(startsWith(paths, paste0(here::here(), "/")),
    substring(paths, nchar(here::here()) + 2L), paths)
  identities <- vapply(seq_along(paths), function(i)
    digest::digest(paste(relative[i], hashes[i], sep = "\n"),
      algo = "sha256", serialize = FALSE), character(1))
  data.frame(source_id = paste(status, identities, sep = ":"), source_file = relative,
    source_sha256 = hashes, provider = "SINAICA / INECC", source_status = status,
    status_basis = "archived acquisition route; no per-reading validation flag",
    source_url = ifelse(status == "validated",
      "https://sinaica.inecc.gob.mx/data.php?tipo=V",
      "https://sinaica.inecc.gob.mx/data.php?tipo=C"),
    query_start = NA_character_, query_end = NA_character_,
    retrieved_at = NA_character_, retrieval_status = "unknown", stringsAsFactors = FALSE)
}

# ----------------------------------------------------------------------------------------
# Function: .cdmx_write_source_manifest
#
#' @param files    Data frame returned by `.cdmx_source_files()`.
#' @param coverage Data frame of parsed and selected row counts per `source_id`.
#' @param out_dir  Directory where the manifest and coverage CSVs are saved.
#' @param out_name Filename stem prefixed to `_source_manifest.csv` and
#   `_source_coverage.csv`.
#' @return Invisibly returns the augmented `files` manifest table.
#' @details Aggregates parsed vs. selected contributions per source file, formats UTC
#   record timestamps, and writes the sibling manifest and coverage CSVs.
# ----------------------------------------------------------------------------------------
.cdmx_write_source_manifest <- function(files, coverage, out_dir, out_name) {
  # Coverage describes parsed records separately from nonnegative analytical contributors.
  totals <- data.table::as.data.table(coverage)[,
    .(parsed_records = sum(n_records), selected_contributions = sum(n_selected),
      units = paste(sort(unique(ifelse(is.na(unit), "unknown", unit))), collapse = "|")),
    by = source_id]
  files <- merge(files, totals, by = "source_id", all.x = TRUE, sort = FALSE)
  files$parsed_records[is.na(files$parsed_records)] <- 0
  files$selected_contributions[is.na(files$selected_contributions)] <- 0
  files$units[is.na(files$units)] <- "unknown"
  coverage <- data.table::as.data.table(coverage)
  for (column in c("first_record", "last_record")) {
    if (inherits(coverage[[column]], "POSIXct")) {
      coverage[, (column) := format(get(column), "%Y-%m-%d %H:%M:%S", tz = "UTC")]
    }
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  data.table::fwrite(files, file.path(out_dir, paste0(out_name, "_source_manifest.csv")))
  data.table::fwrite(coverage, file.path(out_dir, paste0(out_name, "_source_coverage.csv")))
  invisible(files)
}

# ----------------------------------------------------------------------------------------
# Function: .cdmx_merge_memory_engine
#
#' @param csvs                    Character vector of validated CSV paths (Type 1).
#' @param new_source_files        Character vector of raw XLSX/XLS paths (Type 2).
#' @param station_lookup          Data frame from `.prepare_station_lookup()`.
#' @param years                   Integer vector of years to retain.
#' @param tz                      Timezone kept for signature symmetry; timestamps remain
#   naive wall-clock UTC with no DST shift.
#' @param out_dir,out_name        Output directory and dataset stem.
#' @param write_parquet           Logical; write year-partitioned Parquet dataset if TRUE.
#' @param write_rds,write_csv     Logical; write optional single-file outputs.
#' @param cleanup                 Logical; remove source files after success if TRUE.
#' @param verbose                 Logical; print progress diagnostics.
#' @param stations_keep_codes     Optional character vector of station codes to retain.
#' @param include_source_metadata Logical; attach source IDs and write source manifest.
#' @return Arrow Dataset handle (when `write_parquet = TRUE`) or tibble.
#' @details In-memory engine merging validated SINAICA CSVs and raw spreadsheets onto the
#   shared naive-UTC wall-clock convention used across all four cities.
# ----------------------------------------------------------------------------------------
.cdmx_merge_memory_engine <- function(
    csvs,
    new_source_files = NULL,
    station_lookup = NULL,
    years, tz, out_dir, out_name,
    write_parquet, write_rds, write_csv,
    cleanup, verbose, stations_keep_codes = NULL, include_source_metadata = FALSE
) {
  if (isTRUE(verbose)) message("Engine: memory (RAM intensive).")
  source_files <- if (include_source_metadata)
    .cdmx_source_files(csvs, new_source_files) else NULL
  file_metadata <- function(data, path, unit) {
    if (!include_source_metadata) return(data)
    position <- match(path, c(csvs, new_source_files))
    data$source_id <- source_files$source_id[position]
    data$source_status <- source_files$source_status[position]
    data$unit <- unit
    data
  }
  
  # --- [Helpers] --------------------------------------------------------------
  .tnb <- function(x) trimws(gsub("\u00A0", " ", x, fixed = TRUE))
  
  .guess_from_file <- function(base) {
    b <- tolower(base)
    if (grepl("pm10", b)) return("PM10")
    if (grepl("pm2_5|pm2\\.5", b)) return("PM2.5")
    if (grepl("dioxido_de_nitrogeno|\\bno2\\b", b)) return("NO2")
    if (grepl("dioxido_de_azufre|\\bso2\\b", b)) return("SO2")
    if (grepl("ozono|\\bo3\\b", b)) return("O3")
    if (grepl("monoxido.*carbono|\\bco\\b", b)) return("CO")
    NA_character_
  }
  
  .map_param <- function(p) {
    k <- toupper(.tnb(p))
    dplyr::case_when(
      k %in% c("PM10","PARTICULAS MENORES A 10 MICRAS") ~ "pm10",
      k %in% c("PM2.5","PM2,5","PARTICULAS MENORES A 2.5") ~ "pm25",
      k %in% c("OZONO","O3") ~ "ozone",
      k %in% c("DIOXIDO DE NITROGENO","NO2") ~ "no2",
      k %in% c("OXIDOS DE NITROGENO","NOX") ~ "nox",
      k %in% c("MONOXIDO DE NITROGENO","NO") ~ "no",
      k %in% c("MONOXIDO DE CARBONO","CO") ~ "co",
      k %in% c("DIOXIDO DE AZUFRE","SO2") ~ "so2",
      k %in% c("DIOXIDO DE CARBONO","CO2") ~ "co2",
      k %in% c("TEMPERATURA","TEMP") ~ "temperatura",
      k %in% c("HUMEDAD RELATIVA","RH") ~ "rh",
      k %in% c("VELOCIDAD DEL VIENTO","VEL VIENTO") ~ "vel viento",
      k %in% c("DIRECCION DEL VIENTO","DIR VIENTO") ~ "dir viento",
      k %in% c("PRESION BAROMETRICA","PRESION BARO") ~ "presion baro",
      k %in% c("PRECIPITACION","LLUVIA") ~ "precipitacion",
      k %in% c("RADIACION","RADIACION SOLAR") ~ "radiation",
      TRUE ~ NA_character_
    )
  }
  
  .mean_na <- function(x) {
    if (all(is.na(x))) return(NA_real_)
    suppressWarnings(mean(x, na.rm = TRUE))
  }
  
  # Filename metadata parser (consistent with the duckdb engine).
  .parse_filename_meta <- function(path, type = c("csv", "spreadsheet")) {
    fname <- basename(path)
    parts <- strsplit(fname, "__")[[1]]
    if (length(parts) < 4) return(NULL)
    
    if (type == "csv") {
      smca_slug <- parts[1]; st_slug <- parts[3]
    } else {
      smca_slug <- parts[1]; st_slug <- parts[4]
    }
    
    file_key <- paste0(smca_slug, "__", st_slug)
    
    if (!is.null(station_lookup)) {
      match_row <- station_lookup[station_lookup$lookup_key == file_key, ]
      if (nrow(match_row) == 1) {
        return(list(code = match_row$code,
                    name = match_row$station_name_official))
      } else {
        return(NULL)
      }
    }
    return(list(code = substr(toupper(gsub("_", "", st_slug)), 1, 3),
                name = st_slug))
  }
  
  # ---- (1) Read Logic --------------------------------------------------------
  
  # A) Read CSV
  read_one_csv <- function(path) {
    
    if (isTRUE(verbose)) message("… CSV: ", basename(path))
    
    wtxt <- character()
    df <- withCallingHandlers(
      .cdmx_read_primary_csv(path),
      warning = function(w) {
        wtxt <<- c(wtxt, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (!ncol(df)) return(NULL)
    names(df) <- .tnb(names(df))
    
    df <- dplyr::mutate(df, dplyr::across(where(is.character),
                                          ~ dplyr::na_if(.x, "- - - -")))
    
    # Identify parameter column or guess from filename.
    pcol <- intersect(c("Parámetro", "Parametro", "parametro"), names(df))
    if (!length(pcol)) {
      df$parametro <- .cdmx_guess_parameter(path)
      pcol <- "parametro"
    }
    if (!all(c("Fecha", "Hora") %in% names(df))) return(NULL)
    
    # Station columns are headers shaped "Code : Name".
    meta_cols <- c("Fecha", "Hora", "Unidad", "Parámetro", "Parametro", "parametro")
    st_cols <- setdiff(
      names(df)[grepl(":", names(df), fixed = TRUE)], meta_cols
    )
    if (!length(st_cols)) return(NULL)
    
    keep <- intersect(c(pcol[1], "Fecha", "Hora", "Unidad", st_cols), names(df))
    df   <- df[, keep, drop = FALSE]
    
    long <- tidyr::pivot_longer(
      df, cols = dplyr::all_of(st_cols),
      names_to = "station_label", values_to = "value"
    )
    
    # Split "Code : Name" into code and name.
    sp <- t(vapply(
      strsplit(long$station_label, "\\s*:\\s*", perl = TRUE),
      function(x) c(x[1] %||% NA_character_, x[2] %||% NA_character_),
      character(2)
    ))
    station_code <- .tnb(sp[, 1])
    station_name <- .tnb(sp[, 2])
    
    # Keep the catalogue's stations, matched by state, code and name.
    if (!is.null(station_lookup)) {
      checked <- .cdmx_station_columns(unique(long$station_label), basename(path),
                                       station_lookup)
      ok <- long$station_label %in% checked$column[checked$accepted]
      if (!any(ok)) return(NULL)
      long <- long[ok, , drop = FALSE]
      station_code <- station_code[ok]
      station_name <- station_name[ok]
    } else if (!is.null(stations_keep_codes)) {
      keep_set <- unique(stats::na.omit(stations_keep_codes))
      ok <- station_code %in% keep_set
      if (!any(ok)) return(NULL)
      long <- long[ok, , drop = FALSE]
      station_code <- station_code[ok]
      station_name <- station_name[ok]
    }
    
    # Comma = thousands separator (aligned with the duckdb engine).
    long$value <- suppressWarnings(as.numeric(gsub(",", "", long$value, fixed = TRUE)))
    
    # Build the wall-clock timestamp as naive UTC (see DATETIME CONVENTION).
    hr <- suppressWarnings(as.integer(substr(trimws(long$Hora), 1, 2)))
    hr[is.na(hr)] <- 23L
    dates <- as.Date(long$Fecha, format = "%Y-%m-%d")
    missing_date <- is.na(dates)
    dates[missing_date] <- as.Date(long$Fecha[missing_date], format = "%d/%m/%Y")
    dt_chr <- sprintf("%s %02d:00:00", as.character(dates),
                      pmax(0L, pmin(23L, hr)))
    dt_utc <- as.POSIXct(dt_chr, tz = "UTC")
    
    result <- tibble::tibble(
      datetime     = dt_utc,
      station      = station_name,
      station_code = station_code,
      year         = as.integer(format(dt_utc, "%Y", tz = "UTC")),
      parametro    = as.character(long[[pcol[1]]]),
      value        = long$value
    )
    units <- if ("Unidad" %in% names(long)) as.character(long$Unidad) else NA_character_
    file_metadata(result, path, units)
  }
  
  # B) Read XLSX/XLS
  read_one_spreadsheet <- function(path) {
    meta <- .parse_filename_meta(path, type = "spreadsheet")
    if (is.null(meta)) return(NULL)
    
    if (isTRUE(verbose)) message("… Sheet: ", basename(path))
    
    df <- NULL
    if (grepl("\\.xlsx$", path, ignore.case = TRUE)) {
      df <- tryCatch(readxl::read_xlsx(path), error = function(e) NULL)
    } else if (grepl("\\.xls$", path, ignore.case = TRUE)) {
      df <- tryCatch(.read_xls_xml(path), error = function(e) NULL)
    }
    
    if (is.null(df) || nrow(df) == 0) return(NULL)
    
    names(df) <- .tnb(names(df))
    
    df <- dplyr::rename_with(df, ~"parametro",
                             .cols = dplyr::matches("Par.metro|Parametro"))
    df <- dplyr::rename_with(df, ~"date_raw", .cols = dplyr::matches("Fecha"))
    df <- dplyr::rename_with(df, ~"hour_raw", .cols = dplyr::matches("Hora"))
    df <- dplyr::rename_with(df, ~"val", .cols = dplyr::matches("Valor"))
    
    df <- df |>
      dplyr::filter(!is.na(date_raw), !is.na(hour_raw), !is.na(val)) |>
      dplyr::mutate(
        hour_int = as.integer(sub(":.*", "", hour_raw)),
        # Naive UTC wall clock (see DATETIME CONVENTION).
        date_dt = as.POSIXct(date_raw, format = "%Y-%m-%d", tz = "UTC"),
        datetime_utc = date_dt + (hour_int * 3600),
        year_int = as.integer(format(datetime_utc, "%Y", tz = "UTC")),
        value_clean = as.numeric(val),
        st_code = meta$code,
        st_name = meta$name
      ) |>
      dplyr::filter(year_int %in% years)
    
    if (nrow(df) == 0) return(NULL)
    
    result <- tibble::tibble(
      datetime     = df$datetime_utc,
      station      = df$st_name,
      station_code = df$st_code,
      year         = df$year_int,
      parametro    = as.character(df$parametro),
      value        = df$value_clean
    )
    units <- if ("Unidad" %in% names(df)) as.character(df$Unidad) else NA_character_
    file_metadata(result, path, units)
  }
  
  # ---- (2) Execute Reads ----------------------------------------------------
  pieces <- list()
  
  if (length(csvs) > 0) {
    pieces <- c(pieces, Filter(Negate(is.null), lapply(csvs, read_one_csv)))
  }
  
  if (!is.null(new_source_files) && length(new_source_files) > 0) {
    pieces <- c(pieces,
                Filter(Negate(is.null), lapply(new_source_files, read_one_spreadsheet)))
  }
  
  if (!length(pieces)) stop("No usable rows after parsing.")
  long_all <- dplyr::bind_rows(pieces)
  
  # ---- (3) Map parameters ---------------------------------------------------
  long_all <- long_all[long_all$year %in% years, , drop = FALSE]
  long_all$.__var <- .map_param(long_all$parametro)
  long_all <- long_all[!is.na(long_all$.__var), , drop = FALSE]
  long_all <- long_all[long_all$.__var %in% c("pm25", "pm10", "no2", "so2", "co",
                                            "ozone"), , drop = FALSE]
  if (include_source_metadata) {
    coverage <- long_all |>
      dplyr::group_by(source_id, station, station_code, year,
                      pollutant = .__var, unit) |>
      dplyr::summarise(first_record = min(datetime), last_record = max(datetime),
        n_records = dplyr::n(), n_contributing = sum(is.finite(value) & value >= 0),
        n_negative = sum(value < 0, na.rm = TRUE), n_missing = sum(is.na(value)),
        .groups = "drop")
  }
  
  # ---- (4) Aggregate & Pivot ------------------------------------------------
  # Negative concentrations are physically impossible; report then NA them before the
  # hourly mean so a sentinel cannot contaminate the mean it shares with a valid reading.
  neg <- !is.na(long_all$value) & long_all$value < 0
  if (any(neg)) {
    message("-> Masking negative readings (station-year-pollutant):")
    print(as.data.frame(table(station   = long_all$station[neg],
                              year      = long_all$year[neg],
                              pollutant = long_all$.__var[neg])) |>
            subset(Freq > 0), row.names = FALSE)
    long_all$value[neg] <- NA_real_
  }

  aggr <- long_all |>
    dplyr::group_by(datetime, station, station_code, year, .__var) |>
    dplyr::summarise(value = .mean_na(value), .groups = "drop")
  
  wide <- tidyr::pivot_wider(
    aggr,
    id_cols     = c(datetime, station, station_code, year),
    names_from  = .__var,
    values_from = value,
    values_fn   = .mean_na
  )
  
  wide <- dplyr::mutate(wide, dplyr::across(
    tidyselect::where(~ is.double(.x) && !inherits(.x, "POSIXt")),
    ~ ifelse(is.nan(.x), NA_real_, .x)
  ))
  
  # ---- (5) Canonical Station Code -------------------------------------------
  # One code per name. The skeleton join below assumes each name maps to a
  # single code in the data; verified zero multi-code names for CDMX.
  st_ref <- aggr |>
    dplyr::filter(!is.na(station_code), nzchar(station_code)) |>
    dplyr::count(station, station_code, sort = TRUE) |>
    dplyr::group_by(station) |>
    dplyr::slice_max(n, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(station, station_code)
  
  # ---- (6) Hourly Skeleton --------------------------------------------------
  # Naive UTC grid (see DATETIME CONVENTION); no tz conversion.
  skel <- dplyr::bind_rows(lapply(sort(unique(years)), function(yy) {
    t0 <- as.POSIXct(sprintf("%04d-01-01 00:00:00", yy), tz = "UTC")
    t1 <- as.POSIXct(sprintf("%04d-12-31 23:00:00", yy), tz = "UTC")
    stations <- sort(unique(wide$station[wide$year == yy]))
    tidyr::expand_grid(station = stations, datetime = seq(t0, t1, by = "hour"), year = yy)
  }))
  
  wide_full <- skel |>
    dplyr::left_join(st_ref, by = "station") |>
    dplyr::left_join(wide, by = c("station","station_code","datetime","year"))
  for (pol in c("pm25", "pm10", "no2", "so2", "co", "ozone")) {
    if (!pol %in% names(wide_full)) wide_full[[pol]] <- NA_real_
  }
  if (include_source_metadata) {
    contributors <- long_all |>
      dplyr::filter(is.finite(value), value >= 0) |>
      dplyr::inner_join(st_ref, by = c("station", "station_code"))
    selected <- contributors |>
      dplyr::count(source_id, station, station_code, year, pollutant = .__var, unit,
                    name = "n_selected")
    coverage <- dplyr::left_join(coverage, selected,
      by = c("source_id", "station", "station_code", "year", "pollutant", "unit"))
    coverage$n_selected[is.na(coverage$n_selected)] <- 0L
    for (pol in c("pm25", "pm10")) {
      provenance <- contributors |>
        dplyr::filter(.__var == pol) |>
        dplyr::group_by(station, station_code, datetime, year) |>
        dplyr::summarise(source_status = if (dplyr::n_distinct(source_status) > 1L)
          "mixed" else dplyr::first(source_status),
          source_ids = paste(sort(unique(source_id)), collapse = "|"), .groups = "drop")
      names(provenance)[5:6] <- paste0(pol, c("_source_status", "_source_ids"))
      wide_full <- dplyr::left_join(wide_full, provenance,
        by = c("station", "station_code", "datetime", "year"))
      status <- paste0(pol, "_source_status")
      wide_full[[status]][is.na(wide_full[[status]])] <- "unknown"
    }
    .cdmx_write_source_manifest(source_files, coverage, out_dir, out_name)
  }
  
  # ---- (7) Write Artifacts --------------------------------------------------
  # No tz relabel: datetime stays naive, matching Bogota.
  if (isTRUE(write_parquet) && !missing(out_dir) && !missing(out_name)) {
    if (!requireNamespace("arrow", quietly = TRUE)) stop("Need 'arrow'.")
    base <- file.path(out_dir, paste0(out_name, "_dataset"))
    if (dir.exists(base)) unlink(base, recursive = TRUE)
    dir.create(base, recursive = TRUE, showWarnings = FALSE)
    
    arrow::write_dataset(
      dataset = arrow::Table$create(wide_full)$SetColumn(
        which(names(wide_full) == "datetime") - 1L,
        arrow::field("datetime", arrow::timestamp("us")),
        arrow::ChunkedArray$create(as.POSIXct(as.numeric(wide_full$datetime),
          origin = "1970-01-01", tz = "UTC"), type = arrow::timestamp("us"))),
      path = base, format = "parquet",
      partitioning = "year", existing_data_behavior = "overwrite",
      compression = "zstd"
    )
    if (isTRUE(verbose)) {
      n_pq <- length(list.files(base, pattern = "\\.parquet$", recursive = T))
      message("Wrote partitioned dataset -> ", base, " (files: ", n_pq, ")")
    }
    ds <- arrow::open_dataset(base)
    
    if (isTRUE(write_rds)) {
      rds <- file.path(out_dir, paste0(out_name, ".rds"))
      saveRDS(wide_full, rds, compress = "xz")
      if (isTRUE(verbose)) message("Wrote RDS -> ", rds)
    }
    if (isTRUE(write_csv)) {
      csv <- file.path(out_dir, paste0(out_name, ".csv"))
      readr::write_csv(wide_full, csv)
      if (isTRUE(verbose)) message("Wrote CSV -> ", csv)
    }
    if (isTRUE(cleanup)) {
      if (isTRUE(verbose)) message("Removing source CSVs ...")
      invisible(lapply(csvs, function(f) try(unlink(f), TRUE)))
    }
    return(ds)
  }
  
  if (isTRUE(write_rds) && !missing(out_dir) && !missing(out_name)) {
    rds <- file.path(out_dir, paste0(out_name, ".rds"))
    saveRDS(wide_full, rds, compress = "xz")
    if (isTRUE(verbose)) message("Wrote RDS -> ", rds)
  }
  
  if (isTRUE(cleanup)) {
    if (isTRUE(verbose)) message("Removing source CSVs ...")
    invisible(lapply(csvs, function(f) try(unlink(f), TRUE)))
  }
  
  wide_full
}


# ------------------------------------------------------------------------------------------
# Function: .cdmx_aggregate_pollution
#' @param con DuckDB connection with the mapped source records in long_mapped.
#' @param years Requested source-clock calendar years.
#' @param include_source_metadata Retain contributor IDs and feed status.
#' @param verbose Print the year being aggregated.
#' @return NULL, invisibly; creates aggr in the supplied database.
#' @details
#   Each station/code/hour/pollutant group belongs to one year. Aggregating years separately
#   bounds the ordered source-ID states without changing the groups or negative masking.
#   Finite nonnegative readings retain distinct sorted contributor IDs and feed status.
#   The caller still selects a canonical station code using all aggregated years together.
#' @Written_on: October 2026
# ------------------------------------------------------------------------------------------
.cdmx_aggregate_pollution <- function(con, years, include_source_metadata = FALSE,
                                     verbose = FALSE) {
  DBI::dbExecute(con, paste0(
    "CREATE TABLE aggr(datetime TIMESTAMP, station VARCHAR, station_code VARCHAR, ",
    "year INTEGER, var VARCHAR, value DOUBLE, source_status VARCHAR, source_ids VARCHAR);"))
  source_sql <- if (include_source_metadata) paste0(
    "CASE WHEN COUNT(DISTINCT CASE WHEN value >= 0 AND isfinite(value) ",
    "THEN source_status END) > 1 THEN 'mixed' ELSE ",
    "MAX(CASE WHEN value >= 0 AND isfinite(value) THEN source_status END) END ",
    "AS source_status, ",
    "STRING_AGG(DISTINCT CASE WHEN value >= 0 AND isfinite(value) ",
    "THEN source_id END, '|' ORDER BY CASE WHEN value >= 0 AND isfinite(value) ",
    "THEN source_id END) AS source_ids") else
    "NULL AS source_status, NULL AS source_ids"

  for (yy in sort(unique(years))) {
    if (isTRUE(verbose)) message(sprintf("-> Aggregating year %d ...", yy))
    DBI::dbExecute(con, paste0(
      "INSERT INTO aggr SELECT datetime, station, station_code, year, var, ",
      "AVG(CASE WHEN value >= 0 THEN value END) AS value, ", source_sql,
      " FROM long_mapped WHERE var IS NOT NULL AND year = ", yy,
      " GROUP BY 1,2,3,4,5;"))
  }
  invisible(NULL)
}


# --------------------------------------------------------------------------------------------
# Helper: DUCKDB engine (disk-backed; partitioned Parquet dataset)
#' @param csvs               character vector of CSV paths (Type 1 structure)
#' @param new_source_files   character vector of XLSX/XLS paths (Type 2)
#' @param station_lookup     data.frame (lookup_key, code, official_name).
#' @param years              integer vector of years to keep
#' @param tz                 Olson tz; kept for signature symmetry only. Datetimes
#                            are stored as the source wall clock with no tz shift
#                            (see DATETIME CONVENTION).
#' @param out_dir, out_name— output location
#' @param cleanup            logical; remove source files after success
#' @param run_parallel       logical; enable DuckDB multi-threading
#' @param verbose            logical; print progress
#' @Return: Arrow Dataset handle to the dataset folder.
#
# DATETIME CONVENTION (gold standard, shared with the Bogota reader):
#   datetime is staged as VARCHAR ('YYYY-MM-DD HH:MM:SS') and converted back with
#   STRPTIME to a plain (naive) TIMESTAMP. This sidesteps the DuckDB R-driver bug
#   that shifts hours from POSIXct tzone attributes, and avoids AT TIME ZONE, which
#   would *convert* (shift) a naive clock rather than relabel it. The stored clock
#   equals the source clock for any tz argument.
#   DuckDB uses at most four workers, or one when CPU detection is unavailable.
# --------------------------------------------------------------------------------------------
.cdmx_merge_duckdb_engine <- function(
    csvs,
    new_source_files = NULL,
    station_lookup = NULL,
    years, tz, out_dir, out_name, cleanup, run_parallel,
    verbose, include_source_metadata = FALSE
) {
  if (isTRUE(verbose)) message("Engine: duckdb (Mixed Wide-CSV + Strict XLSX).")
  source_files <- if (include_source_metadata)
    .cdmx_source_files(csvs, new_source_files) else NULL
  
  # --- [Checks & Setup] -------------------------------------------------------
  if (!requireNamespace("duckdb", quietly = TRUE) ||
      !requireNamespace("DBI", quietly = TRUE)) stop("Need 'duckdb' & 'DBI'.")
  if (utils::packageVersion("duckdb") < "0.9.2") stop("DuckDB >= 0.9.2.")
  if (!requireNamespace("arrow", quietly = TRUE)) stop("Need 'arrow'.")
  if (!requireNamespace("readxl", quietly = TRUE)) stop("Need 'readxl'.")
  
  # --- [Step 1: DB Connection] ------------------------------------------------
  dbdir <- tempfile("cdmx_duck_")
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = dbdir, read_only = FALSE))
  on.exit({
    try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
    try(unlink(dbdir, recursive = TRUE, force = TRUE), silent = TRUE)
  }, add = TRUE)
  
  thr <- 1L
  if (isTRUE(run_parallel)) {
    cores <- parallel::detectCores()
    if (!is.na(cores)) thr <- max(1L, min(4L, cores - 2L))
  }
  DBI::dbExecute(con, sprintf("PRAGMA threads=%d;", thr))
  DBI::dbExecute(con, "PRAGMA memory_limit='8GB';")
  
  # --- [Step 2: Create Staging] -----------------------------------------------
  # datetime is VARCHAR here (see DATETIME CONVENTION); converted at Step 4.
  DBI::dbExecute(con, paste0(
    "CREATE TABLE staging_long(",
    "datetime VARCHAR, station VARCHAR, station_code VARCHAR, ",
    "year INTEGER, parametro VARCHAR, value DOUBLE, source_id VARCHAR, ",
    "source_status VARCHAR, unit VARCHAR);"
  ))
  
  # --- [Helpers] --------------------------------------------------------------
  .tnb <- function(x) trimws(gsub("\u00A0", " ", x, fixed = TRUE))
  .dq  <- function(id) sprintf('"%s"', gsub('"', '""', id))
  .ds  <- function(s)  sprintf("'%s'", gsub("'", "''", s))
  
  # Serialize POSIXct to naive text, same idea as the Bogota reader.
  
  # XLSX filename parser (strict entity+station matching).
  .parse_xlsx_meta <- function(path) {
    fname <- basename(path)
    parts <- strsplit(fname, "__")[[1]]
    if (length(parts) < 4) return(NULL)
    
    smca_slug <- parts[1]
    st_slug   <- parts[4]
    file_key  <- paste0(smca_slug, "__", st_slug)
    
    if (!is.null(station_lookup)) {
      match_row <- station_lookup[station_lookup$lookup_key == file_key, ]
      if (nrow(match_row) == 1) {
        return(list(code = match_row$code,
                    name = match_row$station_name_official))
      }
      return(NULL)
    }
    return(list(code = substr(toupper(gsub("_", "", st_slug)), 1, 3),
                name = st_slug))
  }
  
  # --- [Step 3A: CSV Logic (Wide Format)] -------------------------------------
  .preclean_to_utf8 <- function(path) {
    wtxt <- character()
    df <- withCallingHandlers(
      .cdmx_read_primary_csv(path),
      warning = function(w) {
        wtxt <<- c(wtxt, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (!ncol(df)) return(NULL)
    names(df) <- .tnb(names(df))
    nb <- "\u00A0"
    is_chr <- vapply(df, is.character, logical(1))
    if (any(is_chr)) {
      df[is_chr] <- lapply(df[is_chr], function(x) {
        x <- gsub(nb, " ", x, fixed = TRUE)
        x <- trimws(x)
        x[x == ""] <- NA_character_
        x[grepl("^[-\\s\u00A0]+$", x)] <- NA_character_
        x
      })
    }
    tmp <- tempfile("cdmx_utf8_", fileext = ".csv")
    readr::write_csv(df, tmp, na = "")
    list(path = tmp, hdr_raw = names(df), warn = unique(wtxt))
  }
  
  insert_one_csv <- function(path) {
    pc <- .preclean_to_utf8(path)
    if (is.null(pc)) return(0L)
    
    tmp <- pc$path
    on.exit(unlink(tmp), add = TRUE)
    cr  <- pc$hdr_raw
    ct  <- .tnb(cr)
    
    f_i <- which(ct == "Fecha")[1]
    h_i <- which(ct == "Hora")[1]
    if (is.na(f_i) || is.na(h_i)) return(0L)
    fecha_q <- .dq(cr[f_i])
    hora_q  <- .dq(cr[h_i])
    
    # Parameter column or filename fallback.
    p_i <- which(ct %in% c("Parámetro","Parametro","parametro"))[1]
    if (!is.na(p_i)) {
      param_sel <- paste0(.dq(cr[p_i]), " AS param_src")
    } else {
      g <- .cdmx_guess_parameter(path)
      if (is.na(g)) return(0L)
      param_sel <- paste0(.ds(g), " AS param_src")
    }
    
    # Station columns shaped "CODE : Name"; keep the catalogue's stations, matched by
    # state, code and name (see .cdmx_station_columns()).
    meta_cols <- c("Fecha","Hora","Unidad","Parámetro","Parametro","parametro")
    potential_st_cols <- setdiff(cr, meta_cols)

    valid_st_cols <- character()
    if (!is.null(station_lookup)) {
      checked <- .cdmx_station_columns(potential_st_cols, basename(path), station_lookup)
      valid_st_cols <- checked$column[checked$accepted]
    } else {
      valid_st_cols <- potential_st_cols[grepl(":", potential_st_cols)]
    }
    
    if (length(valid_st_cols) == 0) return(0L)
    
    unp_in <- paste(vapply(valid_st_cols, .dq, character(1)), collapse=",")
    ylist  <- paste(sort(unique(years)), collapse=",")
    
    # Build a naive TIMESTAMP from date + hour, then format it to ISO TEXT.
    # No AT TIME ZONE: the wall clock is preserved (see DATETIME CONVENTION).
    from_where <- paste0(
      "FROM (SELECT *, ", param_sel, ", ",
      " COALESCE(TRY_STRPTIME(", fecha_q, ",'%Y-%m-%d'), ",
      "          TRY_STRPTIME(", fecha_q, ",'%d/%m/%Y')) AS d, ",
      " GREATEST(0, LEAST(23, TRY_CAST(SUBSTR(TRIM(", hora_q,
      "),1,2) AS INTEGER))) AS h ",
      " FROM read_csv_auto(", .ds(tmp),
      ", HEADER=TRUE, ALL_VARCHAR=TRUE, ENCODING='utf-8', ",
      "IGNORE_ERRORS=TRUE)) t ",
      "UNPIVOT INCLUDE NULLS (val FOR st IN (", unp_in, ")) u ",
      "WHERE d IS NOT NULL ",
      " AND EXTRACT(YEAR FROM (CAST(d AS TIMESTAMP) + ",
      "(h * INTERVAL 1 HOUR))) IN (", ylist, ")"
    )
    
    # datetime stored as ISO TEXT (naive). STRPTIME converts it back later.
    dt_expr <- paste0(
      "STRFTIME(CAST(d AS TIMESTAMP) + (h * INTERVAL 1 HOUR), ",
      "'%Y-%m-%d %H:%M:%S')"
    )
    position <- match(path, c(csvs, new_source_files))
    source_sql <- if (include_source_metadata) paste0(
      .ds(source_files$source_id[position]), ", ",
      .ds(source_files$source_status[position])) else "NULL, NULL"
    unit_sql <- if ("Unidad" %in% cr) .dq("Unidad") else "NULL"
    
    insert_sql <- paste0(
      "INSERT INTO staging_long SELECT ", dt_expr, " AS datetime, ",
      "COALESCE(NULLIF(REGEXP_EXTRACT(st, '^.*?\\s*:\\s*(.*)$', 1), ''), st) ",
      "AS station, ",
      "NULLIF(REGEXP_EXTRACT(st, '^(.*?)\\s*:\\s*', 1), '') AS station_code, ",
      "EXTRACT(YEAR FROM (CAST(d AS TIMESTAMP) + (h * INTERVAL 1 HOUR))) ",
      "AS year, param_src AS parametro, ",
      "TRY_CAST(REPLACE(TRIM(val), ',', '') AS DOUBLE) AS value, ",
      source_sql, ", ", unit_sql, " AS unit ",
      from_where, ";"
    )
    
    DBI::dbExecute(con, insert_sql)
    return(1L)
  }
  
  # --- [Step 3B: XLSX Logic (Single Station)] ---------------------------------
  insert_spreadsheet <- function(path) {
    meta <- .parse_xlsx_meta(path)
    if (is.null(meta)) return(0L)
    
    df <- NULL
    if (grepl("\\.xlsx$", path, ignore.case = TRUE)) {
      df <- tryCatch(readxl::read_xlsx(path), error = function(e) NULL)
    } else if (grepl("\\.xls$", path, ignore.case = TRUE)) {
      df <- tryCatch(.read_xls_xml(path), error = function(e) NULL)
    }
    
    if (is.null(df) || nrow(df) == 0) return(0L)
    
    names(df) <- .tnb(names(df))
    df <- dplyr::rename_with(df, ~"parametro",
                             .cols = dplyr::matches("Par.metro|Parametro"))
    df <- dplyr::rename_with(df, ~"date_raw",  .cols = dplyr::matches("Fecha"))
    df <- dplyr::rename_with(df, ~"hour_raw",  .cols = dplyr::matches("Hora"))
    df <- dplyr::rename_with(df, ~"val",       .cols = dplyr::matches("Valor"))
    
    df <- df |>
      dplyr::filter(!is.na(date_raw), !is.na(hour_raw), !is.na(val)) |>
      dplyr::mutate(
        hour_int = as.integer(sub(":.*", "", hour_raw)),
        # Naive UTC wall clock (see DATETIME CONVENTION).
        date_dt = as.POSIXct(date_raw, format = "%Y-%m-%d", tz = "UTC"),
        datetime_utc = date_dt + (hour_int * 3600),
        year_int = as.integer(format(datetime_utc, "%Y", tz = "UTC")),
        value_clean = as.numeric(val),
        st_code = meta$code,
        st_name = meta$name
      ) |>
      dplyr::filter(year_int %in% years)
    
    if (nrow(df) == 0) return(0L)
    
    # Serialize the POSIXct to ISO TEXT and INSERT as VARCHAR, mirroring the
    # CSV path. This avoids the dbWriteTable(POSIXct -> TIMESTAMP) driver path
    # that can shift hours (the bug DATETIME CONVENTION exists to prevent).
    out <- data.frame(
      datetime     = to_iso(df$datetime_utc),
      station      = df$st_name,
      station_code = df$st_code,
      year         = df$year_int,
      parametro    = as.character(df$parametro),
      value        = as.numeric(df$value_clean),
      stringsAsFactors = FALSE
    )
    position <- match(path, c(csvs, new_source_files))
    out$source_id <- if (include_source_metadata)
      source_files$source_id[position] else NA_character_
    out$source_status <- if (include_source_metadata)
      source_files$source_status[position] else NA_character_
    out$unit <- if ("Unidad" %in% names(df)) as.character(df$Unidad) else NA_character_
    
    DBI::dbWriteTable(con, "temp_xlsx_load", out,
                      append = FALSE, overwrite = TRUE)
    DBI::dbExecute(con, paste0(
      "INSERT INTO staging_long SELECT datetime, station, station_code, ",
      "year, parametro, value, source_id, source_status, unit FROM temp_xlsx_load"
    ))
    return(nrow(out))
  }
  
  # --- [Step 3C: Execution] ---------------------------------------------------
  total_ins <- 0L
  
  if (length(csvs) > 0) {
    if (isTRUE(verbose)) message("--> Processing CSVs (Wide Format)...")
    for (pth in csvs) {
      ins <- insert_one_csv(pth)
      total_ins <- total_ins + ins
    }
  }
  
  if (!is.null(new_source_files) && length(new_source_files) > 0) {
    if (isTRUE(verbose)) message("--> Processing XLSX sources (Single Stn)...")
    for (f in new_source_files) {
      n <- insert_spreadsheet(f)
      total_ins <- total_ins + n
      if (isTRUE(verbose) && n > 0) {
        message(sprintf("   + %s: %d rows", basename(f), n))
      }
    }
  }
  
  # --- [Step 4: Mapping] ------------------------------------------------------
  # STRPTIME converts the staged ISO TEXT back to a naive TIMESTAMP here.
  DBI::dbExecute(con, paste0(
    "CREATE TABLE long_mapped AS SELECT ",
    "STRPTIME(datetime, '%Y-%m-%d %H:%M:%S') AS datetime, ",
    "station, station_code, year, ",
    "CASE ",
    "WHEN UPPER(TRIM(parametro)) IN ",
    "  ('PM10','PARTICULAS MENORES A 10 MICRAS') THEN 'pm10' ",
    "WHEN UPPER(TRIM(parametro)) IN ",
    "  ('PM2.5','PM2,5','PARTICULAS MENORES A 2.5') THEN 'pm25' ",
    "WHEN UPPER(TRIM(parametro)) IN ('OZONO','O3') THEN 'ozone' ",
    "WHEN UPPER(TRIM(parametro)) IN ('DIOXIDO DE NITROGENO','NO2') THEN 'no2' ",
    "WHEN UPPER(TRIM(parametro)) IN ('DIOXIDO DE AZUFRE','SO2') THEN 'so2' ",
    "WHEN UPPER(TRIM(parametro)) IN ('MONOXIDO DE CARBONO','CO') THEN 'co' ",
    "ELSE NULL END AS var, value, source_id, source_status, unit ",
    "FROM staging_long WHERE parametro IS NOT NULL;"
  ))
  
  # Negative concentrations are physically impossible; report then drop them before the
  # hourly AVG so a sentinel cannot contaminate the mean it shares with a valid reading.
  neg_rep <- DBI::dbGetQuery(con, paste0(
    "SELECT station, year, var AS pollutant, COUNT(*) AS n_negative, ",
    "MIN(value) AS min_value FROM long_mapped ",
    "WHERE var IS NOT NULL AND value < 0 GROUP BY 1,2,3 ORDER BY 4 DESC;"
  ))
  if (nrow(neg_rep) > 0L) {
    message("-> Masking negative readings (station-year-pollutant):")
    print(neg_rep, row.names = FALSE)
  }

  .cdmx_aggregate_pollution(con, years = years,
                           include_source_metadata = include_source_metadata,
                           verbose = verbose)

  # One canonical code per name (handles slight code variations).
  DBI::dbExecute(con, paste0(
    "CREATE TABLE st_ref AS SELECT station, station_code FROM (",
    "SELECT station, station_code, COUNT(*) AS n, ",
    "ROW_NUMBER() OVER(PARTITION BY station ORDER BY COUNT(*) DESC) AS rn ",
    "FROM aggr WHERE station_code IS NOT NULL AND station_code <> '' ",
    "GROUP BY 1,2) t WHERE rn = 1;"
  ))
  if (include_source_metadata) {
    coverage <- DBI::dbGetQuery(con, paste0(
      "SELECT source_id, station, station_code, year, var AS pollutant, unit, ",
      "STRFTIME(MIN(datetime), '%Y-%m-%d %H:%M:%S') AS first_record, ",
      "STRFTIME(MAX(datetime), '%Y-%m-%d %H:%M:%S') AS last_record, ",
      "COUNT(*) AS n_records, ",
      "COUNT(*) FILTER (WHERE value >= 0 AND isfinite(value)) AS n_contributing, ",
      "COUNT(*) FILTER (WHERE value < 0) AS n_negative, ",
      "COUNT(*) FILTER (WHERE value IS NULL) AS n_missing, ",
      "COUNT(*) FILTER (WHERE value >= 0 AND isfinite(value) AND ",
      "station_code = (SELECT station_code FROM st_ref ",
      "WHERE st_ref.station = long_mapped.station)) AS n_selected ",
      "FROM long_mapped WHERE var IS NOT NULL GROUP BY 1,2,3,4,5,6;"))
    .cdmx_write_source_manifest(source_files, coverage, out_dir, out_name)
  }
  
  # --- [Step 5: Write Parquet] ------------------------------------------------
  # Naive hourly grid; no AT TIME ZONE (see DATETIME CONVENTION).
  parquet_codec <- "SNAPPY"
  base <- file.path(out_dir, paste0(out_name, "_dataset"))
  # A complete rebuild must not retain partitions from removed years or source files.
  if (dir.exists(base)) unlink(base, recursive = TRUE)
  dir.create(base, recursive = TRUE, showWarnings = FALSE)
  
  yrs <- sort(unique(years))
  
  for (yy in yrs) {
    if (isTRUE(verbose)) message(sprintf("-> Writing year %d ...", yy))
    DBI::dbExecute(con, sprintf(
      "CREATE TEMP TABLE aggr_y AS SELECT * FROM aggr WHERE year = %d;", yy
    ))

    # Pivot before joining the calendar, preserving the canonical-code predicate.
    DBI::dbExecute(con, paste0(
      "CREATE TEMP TABLE wide_y AS SELECT a.datetime, a.station, a.station_code, ",
      paste(vapply(c("pm25", "pm10", "no2", "so2", "co", "ozone"), function(pol)
        paste0("AVG(CASE WHEN a.var='", pol, "' THEN a.value END) AS ", pol),
        character(1)), collapse = ", "),
      if (include_source_metadata) paste0(vapply(c("pm25", "pm10"), function(pol)
        paste0(", MAX(CASE WHEN a.var='", pol,
          "' THEN a.source_status END) AS ", pol, "_source_status, ",
          "MAX(CASE WHEN a.var='", pol, "' THEN a.source_ids END) AS ",
          pol, "_source_ids"), character(1)), collapse = "") else "",
      " FROM aggr_y a LEFT JOIN st_ref sr ON a.station = sr.station ",
      "WHERE COALESCE(sr.station_code, a.station_code) = a.station_code ",
      "GROUP BY 1,2,3;"))
    
    hours_sql <- paste0(
      "SELECT gs.ts AS datetime FROM generate_series(TIMESTAMP '",
      yy, "-01-01 00:00:00', TIMESTAMP '",
      yy, "-12-31 23:00:00', INTERVAL 1 HOUR) AS gs(ts)"
    )
    
    sql_copy_y <- paste0(
      "COPY (",
      "WITH stations AS (SELECT DISTINCT station FROM aggr_y), ",
      "hours AS (", hours_sql, "), ",
      "sk AS (SELECT s.station, h.datetime FROM stations s ",
      "       CROSS JOIN hours h) ",
      "SELECT sk.datetime, sk.station, sr.station_code, ", yy, " AS year, ",
      " a.pm25, a.pm10, a.no2, a.so2, a.co, a.ozone ",
      if (include_source_metadata) paste0(vapply(c("pm25", "pm10"), function(pol)
        paste0(", COALESCE(a.", pol, "_source_status, 'unknown') AS ",
          pol, "_source_status, a.", pol, "_source_ids"), character(1)),
        collapse = "") else "",
      " FROM sk ",
      "LEFT JOIN st_ref sr ON sk.station = sr.station ",
      "LEFT JOIN wide_y a ON sk.station = a.station ",
      "  AND sk.datetime = a.datetime ",
      "ORDER BY sk.station, sk.datetime ",
      ") TO ", .ds(base), " (FORMAT PARQUET, COMPRESSION ", parquet_codec,
      ", PARTITION_BY (year), OVERWRITE_OR_IGNORE TRUE);"
    )
    
    DBI::dbExecute(con, sql_copy_y)
    DBI::dbExecute(con, "DROP TABLE aggr_y;")
    DBI::dbExecute(con, "DROP TABLE wide_y;")
  }
  
  if (isTRUE(cleanup)) {
    invisible(lapply(csvs, function(f) try(unlink(f), TRUE)))
  }
  arrow::open_dataset(base)
}


# ============================================================================================
#  CDMX-specific functions for processing data - main function and tiny helpers
# ============================================================================================

# --------------------------------------------------------------------------------------------
# Function: cdmx_merge_pollution_data
#' @param primary_data_dir     folder with .csv files
#' @param secondary_data_dir   folder with .xls/xlsx files
#' @param stations_sf          sf dataframe containing stations' info
#' @param tz                   Retained for compatibility; no source-clock conversion.
#' @param years                Requested source-clock calendar years.
#' @param cleanup              remove source CSVs after success (default FALSE)
#' @param out_dir, out_name  — output location (dataset goes to "<name>_dataset/")
#' @param write_parquet        TRUE → write Parquet artifacts
#                             • memory: per-year partitioned dataset via {arrow}
#                             • duckdb: per-year partitioned dataset via COPY
#' @param write_rds, write_csv — optional single-file extras (memory engine)
#' @param verbose             print progress (default TRUE)
#' @param engine              "duckdb" (default) or "memory".
#' @param include_source_metadata Retain actual contributor IDs and feed status; FALSE.
#' @Return: Arrow Dataset handle (if Parquet written) else tibble. With stations_sf, also
#          writes <out_name>_station_columns.csv in out_dir: every station column of the
#          primary CSVs (state, network, code, name, accepted, n_files).
#' @Steps : (1) discover sources, (2) record the station columns, (3) use the requested
#          engine: memory or duckdb.
#' @details
#   STATION COLUMNS:
#     A primary CSV holds one column per station of a state's networks, headed
#     "CODE : Name". Only columns matching a catalogue station of the buffer by state,
#     code and name enter (.cdmx_station_columns(), which explains why codes alone fail).
#   NEGATIVE READINGS:
#     secondary_data_dir holds SINAICA's unvalidated "Datos crudos" feed, which ships no
#     per-reading validity flag. The 2023 CALPULALPAN audit found negative readings and
#     an unexplained numerical lattice; no instrument cause was established. A concentration
#     below zero is physically impossible, so both engines drop those readings before the
#     hourly mean; after the mean they would be indistinguishable from a low valid hour.
#     Downstream outlier detection cannot catch them: it flags only values above the
#     station-month p99. Counts print per station-year-pollutant so the loss is auditable
#     for documented review. No automatic station or station-year exclusion is applied.
#' @Written_on: 20/08/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
cdmx_merge_pollution_data <- function(
    primary_data_dir,        
    secondary_data_dir = NULL,
    stations_sf = NULL,
    tz = "America/Mexico_City",
    years = 2000:2023,
    cleanup = FALSE,
    out_dir,
    out_name,
    write_parquet = TRUE,
    verbose = TRUE,
    engine = "duckdb",
    include_source_metadata = FALSE
) {
  
  # 1. Prepare Lookup
  st_lookup <- NULL
  if (!is.null(stations_sf)) {
    st_lookup <- .prepare_station_lookup(stations_sf)
    if(verbose) message(sprintf("Generated lookup for %d valid stations.", nrow(st_lookup)))
  }
  
  # 2. Discover Files
  csvs <- list.files(primary_data_dir, pattern = "\\.csv$", 
                     full.names = TRUE, recursive = TRUE)
  
  new_files <- character()
  if (!is.null(secondary_data_dir) && dir.exists(secondary_data_dir)) {
    # Match both .xls and .xlsx
    new_files <- list.files(secondary_data_dir, pattern = "\\.xls$|\\.xlsx$", 
                            full.names = TRUE, recursive = TRUE)
  }
  
  if (length(csvs) == 0 && length(new_files) == 0) stop("No data files found.")

  # 3. Record every station column of the primary CSVs and whether it enters; the
  #    engines apply the same decision (see .cdmx_station_columns()).
  if (!is.null(st_lookup) && length(csvs)) {
    columns <- data.table::rbindlist(lapply(csvs, function(path) {
      header <- names(readr::read_csv(path, n_max = 0, show_col_types = FALSE,
        col_types = readr::cols(.default = readr::col_character()),
        locale = readr::locale(encoding = "Latin1")))
      checked <- .cdmx_station_columns(trimws(gsub(" ", " ", header, fixed = TRUE)),
                                       basename(path), st_lookup)
      checked$network <- rep(strsplit(basename(path), "__")[[1]][2], nrow(checked))
      checked
    }))
    columns <- columns[, .(n_files = .N), by = .(state, network, code, name, accepted)]
    columns <- columns[order(!accepted, state, network, code, name)]
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    data.table::fwrite(columns,
                       file.path(out_dir, paste0(out_name, "_station_columns.csv")))
  }

  # 4. Run Engine (pass raw XLS/XLSX files directly to the selected engine)
  if (engine == "duckdb") {
    .cdmx_merge_duckdb_engine(
      csvs = csvs,
      new_source_files = new_files,
      station_lookup = st_lookup,
      years = years,
      tz = tz,
      out_dir = out_dir,
      out_name = out_name,
      cleanup = cleanup,
      run_parallel = TRUE,
      verbose = verbose,
      include_source_metadata = include_source_metadata
    )
  } else {
    .cdmx_merge_memory_engine(
      csvs = csvs,
      new_source_files = new_files,
      station_lookup = st_lookup,
      years = years,
      tz = tz,
      out_dir = out_dir,
      out_name = out_name,
      write_parquet = write_parquet,
      write_rds = TRUE, write_csv = FALSE,
      cleanup = cleanup,
      verbose = verbose,
      include_source_metadata = include_source_metadata
    )
  }
}


# Correct the documented catalog spelling differences without merging real stations.
#' @param locations Station-location table with a station column.
#' @param corrections Named vector mapping catalog spellings to measurement spellings.
#' @return A corrected table; all other names, rows and columns remain unchanged.
cdmx_correct_station_names <- function(locations, corrections) {
  matched <- match(locations$station, names(corrections))
  locations$station[!is.na(matched)] <- corrections[matched[!is.na(matched)]]
  locations
}

# --------------------------------------------------------------------------------------------
# Function: cdmx_filter_stations_in_metro
#' @param station_location        data.frame/tibble with lon/lat columns
#' @param metro_area              sf (MULTI)POLYGON of the metropolitan area
#' @param radius_km               numeric; max distance to keep (default 20)
#' @param lon_col                 name of longitude column (default "lon")
#' @param lat_col                 name of latitude column  (default "lat")
#' @param stations_epsg           EPSG for lon/lat (default 4326 WGS84)
#' @param out_file GeoPackage path; NULL returns the sf object without saving it.
#' @param overwrite_gpkg           logical; overwrite output GeoPackage if exists
#' @param dissolve                logical; TRUE unions metro polygons (default TRUE)
#' @param verbose                 logical; TRUE prints summary (default TRUE)
#' @return     sf POINT data.frame of stations filtered to inside/near metro_area
#' @Purpose   : Keep stations that lie inside or within 'radius_km' km from the
#              metropolitan area polygon. Builds geometry from lon/lat, aligns
#              CRS for accurate distance, and filters using geodesic-safe
#              distances (projects to meters when needed).
#' @Written_on: 15/09/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
cdmx_filter_stations_in_metro <- function(
    station_location,
    metro_area,
    radius_km      = 20,
    lon_col        = "lon",
    lat_col        = "lat",
    stations_epsg  = 4326,
    out_file       = here::here("data", "interim", "geospatial_data_filtered", "CDMX.gpkg"),
    overwrite_gpkg = TRUE,
    dissolve       = TRUE,
    verbose        = TRUE
) {
  # 0) deps and basic checks ---------------------------------------------------
  if (!inherits(metro_area, "sf"))
    stop("'metro_area' must be an sf object.")
  if (!all(c(lon_col, lat_col) %in% names(station_location)))
    stop("Columns ", lon_col, " and ", lat_col, " not found in stations.")

  # Guarantee output directory exists
  if (!is.null(out_file)) {
    dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  }
  
  # 1) drop NA coords; convert stations → sf POINT (lon/lat) ------------------
  st_df <- station_location[
    stats::complete.cases(station_location[, c(lon_col, lat_col)]), , drop = FALSE
  ]
  if (!nrow(st_df)) stop("No stations with non-missing lon/lat.")
  st_sf <- sf::st_as_sf(
    st_df,
    coords = c(lon_col, lat_col),
    crs    = stations_epsg,
    remove = FALSE
  )
  
  # 2) pick a working CRS in meters, centred on the metro area ----------------
  #    CDMX default projected CRS has scale factor error: EPSG:6372 is 0.99712 at 19.4N
  #    Thus the buffer of 20 km turns into 20.058 km
  proj_m <- aeqd_for(metro_area)

  # 3) prepare metro polygon on that grid: valid geometry; optionally dissolve -
  #    Repair is planar, so it runs projected rather than through s2.
  metro_m <- sf::st_make_valid(sf::st_transform(metro_area, proj_m))
  if (dissolve) metro_m <- sf::st_union(metro_m)

  # 4) put the stations on the same grid --------------------------------------
  st_m <- sf::st_transform(st_sf, proj_m)
  
  # 5) compute keep mask: inside OR within radius_km (meters) -----------------
  radius_m <- radius_km * 1000
  
  # Fast: within-distance against dissolved polygon
  within_dist <- sf::st_is_within_distance(st_m, metro_m, dist = radius_m)
  keep <- lengths(within_dist) > 0
  
  # 6) subset; report; return sf ----------------------------------------------
  out <- st_m[keep, , drop = FALSE]
  if (isTRUE(verbose)) {
    message("Stations input: ", nrow(st_sf),
            " | kept: ", nrow(out),
            " | radius: ", radius_km, " km")
  }
  
  # 7) return in original lon/lat CRS (often handy) -----------------
  out <- sf::st_transform(out, stations_epsg)
  
  if (is.null(out_file)) return(out)

  # 8) Write GeoPackage
  if (file.exists(out_file) && !overwrite_gpkg) {
    if (!verbose) message("-> Output exists and overwrite_gpkg=FALSE: ", out_file)
  } else {
    if (!verbose) message("Writing GeoPackage -> ", out_file)
    if (file.exists(out_file) && overwrite_gpkg) unlink(out_file, force = TRUE)
    suppressMessages(sf::st_write(out, out_file, verbose = TRUE))
  }
  
  # 9) Friendly summary
  if (!verbose) {
    message("[ok] Done. Selected ", row(out), " stations that at most", radius_km,
            " km from the metro area")
  }

  return(out)
}


# --------------------------------------------------------------------------------------------
# Function: mexico_filter_census
#' @param census_dir         folder containing Censo2020_CA_*.zip files
#' @param out_dir            where to write the extracted PersonasXX.csv files
#' @param overwrite          re-extract if output file exists (default FALSE)
#' @param quiet              suppress messages (default FALSE)
#' @return     tibble with columns: file, size, type, state_zip
#' @Purpose   : Scan folder for Mexico Census 2020 Zips (CSV format), locate 
#              the "Personas" file inside each, and extract it directly to
#              out_dir (flattening structure).
#' @Written_on: 05/09/2025
#' @Written_by: Marcos Paulo
# --------------------------------------------------------------------------------------------
mexico_filter_census <- function(
    census_dir = here::here("data", "downloads", "census_mx"),
    out_dir    = here::here("data", "interim", "census_extracted", "Mexico_2020"),
    overwrite  = FALSE,
    quiet      = FALSE
) {
  # --- 1. Checks and Setup ----------------------------------------------------
  if (!dir.exists(census_dir)) stop("Census source dir not found: ", census_dir)
  
  for (pkg in c("tibble", "tools", "utils")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("Package '", pkg, "' is required.")
    }
  }
  
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  # --- 2. Locate Source Zips --------------------------------------------------
  # Pattern matches "Censo2020_CA_" + any state code + "_csv.zip"
  zip_files <- list.files(
    census_dir, 
    pattern    = "Censo2020_CA_.*_csv\\.zip$", 
    full.names = TRUE, 
    ignore.case = TRUE
  )
  
  if (length(zip_files) == 0) {
    stop("No census ZIP files found in: ", census_dir)
  }
  
  if (!quiet) {
    message("Found ", length(zip_files), " ZIPs in source directory.")
  }
  
  extracted_files <- character()
  
  # --- 3. Process Each Zip ----------------------------------------------------
  for (zip_path in zip_files) {
    zip_name <- basename(zip_path)
    
    # List contents of the ZIP without extracting
    # unzip(list=TRUE) returns a dataframe with Name, Length, Date
    zip_contents <- utils::unzip(zip_path, list = TRUE)
    
    # Find the "Personas" file (usually in 'conjunto_de_datos/' subfolder)
    # We look for 'Personas' followed by digits (the state code) and .csv
    target_row <- grep(
      pattern = "Personas[0-9]+\\.[Cc][Ss][Vv]$", 
      x       = zip_contents$Name, 
      value   = FALSE
    )
    
    if (length(target_row) == 0) {
      warning("Skipping ", zip_name, ": 'Personas' CSV not found inside.")
      next
    }
    
    # Get the full internal path (e.g., "conjunto_de_datos/Personas09.csv")
    file_internal <- zip_contents$Name[target_row[1]]
    file_base     <- basename(file_internal)
    dest_path     <- file.path(out_dir, file_base)
    
    # Check overwrite condition
    if (file.exists(dest_path) && !isTRUE(overwrite)) {
      if (!quiet) message("-> Skipped (exists): ", file_base)
      extracted_files <- c(extracted_files, dest_path)
      next
    }
    
    # Extract ONLY that specific file
    # junkpaths = TRUE flattens the structure (drops 'conjunto_de_datos/')
    if (!quiet) message("Extracting ", file_base, " from ", zip_name)
    
    tryCatch({
      utils::unzip(
        zipfile   = zip_path,
        files     = file_internal,
        exdir     = out_dir,
        junkpaths = TRUE,
        overwrite = TRUE
      )
      extracted_files <- c(extracted_files, dest_path)
    }, error = function(e) {
      warning("Failed to extract ", file_base, ": ", e$message)
    })
  }
  
  # --- 4. Build Index ---------------------------------------------------------
  if (length(extracted_files) == 0) {
    if (!quiet) message("No files were extracted or found.")
    return(tibble::tibble(
      file = character(), 
      size = numeric(), 
      type = character()
    ))
  }
  
  # Standardize paths and get info
  extracted_files <- normalizePath(extracted_files, mustWork = FALSE)
  info <- file.info(extracted_files)
  
  index <- tibble::tibble(
    file = extracted_files,
    size = info$size,
    type = tools::file_ext(extracted_files)
  )
  
  if (!quiet) {
    message("[ok] Process complete. ", nrow(index), " files available in output.")
  }
  
  return(index)
}


# --------------------------------------------------------------------------------------------
# Function: mexico_harmonize_census_data
#
#' @param extract_index data.frame; output from mexico_filter_census.
#' @param metro_codes  vector; municipality codes to keep. If NULL, keeps all.
#' @param out_dir      string; output folder for processed data.
#' @param quiet        logical; suppress progress messages. Default FALSE.
#
#' @param return_data TRUE returns individual/collapsed tables; FALSE returns saved paths.
#' @return Individual/collapsed tables, or named paths when return_data is FALSE.
#           census_metro_individual_2020.parquet and collapse_metro_area_2020.parquet.
#           Parquet stores the column types instead of leaving them to a CSV reader's
#           guess. CVE_MUN is deliberately numeric here, matching cfg$cities_in_metro;
#           the gpkg side is the padded "09002" string, so joins against spatial data
#           pad the census side with canonical_geo_id(width = 5) at the join.
#
#' @Purpose:
#   Harmonizes schooling into years of education, harmonizes demographic and
#   labor variables, filters adults aged 25+, and collapses to municipality level.
#   Income (INGTRMEN) is harmonized and winsorized so the IDW estimator can
#   build income deciles downstream.
#' @details
#   Read only the twelve required source fields and select metropolitan municipalities
#   before harmonizing them. Filtering does not materialize unused census columns.
#   Retain all ages in the individual file. Income cutoffs pool all retained files and ages:
#   the first percentile uses positive income, and the 99th uses all nonmissing income.
#   Retain the R type-7 quantiles, weights and adult collapse.
#
#   Education. NIVACAD is the highest level with an approved grade, ESCOLARI the last
#   grade approved in it and ESCOACUM INEGI's accumulated years, which count a
#   licenciatura as four years. harmonize_education_mx() codes completed years under
#   the paper's rule: ESCOACUM up to secundaria (0-9); preparatoria, bachillerato
#   tecnologico, technical studies after secundaria and normal after primaria or
#   secundaria 10-12, capped at 12 (tab1_mexico of the data appendix); technical
#   studies after preparatoria 12 + grade (13-16); licenciatura and normal de
#   licenciatura 12 + grade for one to three grades and 17 from four grades, the
#   bachelor's; especialidad 19; maestria 17 after one grade (a bachelor's) and 19 from
#   two; doctorado 19 for one to three grades and 23 from four. Grade or level 99 (no
#   especificado) is missing. assign_education_levels() then derives the six bands and
#   edu_level. Attendance (ASISTEN) is not read: only approved grades count, so a year in
#   progress never does, and ASISTEN does not say which level is attended (a graduate
#   starting a maestria looks like a fifth-year licenciatura student).
#
#' @Written_on : 05/02/2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------------
mexico_harmonize_census_data <- function(
    extract_index,
    metro_codes = NULL,
    out_dir     = here::here("data", "working_data", "Mexico_2020"),
    quiet       = FALSE,
    return_data = TRUE
) {
  
  # Check required packages
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("dplyr required.")
  }
  if (!requireNamespace("vroom", quietly = TRUE)) {
    stop("vroom required.")
  }
  if (!requireNamespace("stringr", quietly = TRUE)) {
    stop("stringr required.")
  }
  
  # Create output folder
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  
  # Compute the pooled income caps; apply them to positive readings only.
  .winsorize_income <- function(x) {
    pos <- x[!is.na(x) & x > 0]
    
    # Nothing to cap if there are no positive incomes.
    if (length(pos) == 0L) {
      return(x)
    }
    
    lo <- stats::quantile(pos, 0.01, na.rm = TRUE)
    hi <- stats::quantile(x,   0.99, na.rm = TRUE)
    
    # Apply caps only to positive incomes; zeros and NA pass through.
    ifelse(!is.na(x) & x > 0, pmin(pmax(x, lo), hi), x)
  }
  
  # Code level and grade into completed years; see @details: education.
  harmonize_education_mx <- function(df) {
    level       <- as.numeric(df$NIVACAD)
    grade       <- as.numeric(df$ESCOLARI)
    accumulated <- as.numeric(df$ESCOACUM)

    df$escolaridad <- dplyr::case_when(
      accumulated == 0                             ~ 0,
      level == 99 | grade == 99 | accumulated == 99 ~ NA_real_,
      level %in% c(2, 3, 6)                        ~ accumulated,
      level %in% c(4, 5, 7, 9)                     ~ pmin(accumulated, 12),
      level == 8                                   ~ 12 + pmin(grade, 4),
      level %in% c(10, 11) & grade >= 4            ~ 17,
      level %in% c(10, 11)                         ~ 12 + grade,
      level == 12                                  ~ 19,
      level == 13 & grade >= 2                     ~ 19,
      level == 13                                  ~ 17,
      level == 14 & grade >= 4                     ~ 23,
      level == 14                                  ~ 19,
      TRUE                                         ~ NA_real_)

    assign_education_levels(df, years_col = "escolaridad")
  }
  
  # Process one census file
  process_mx_file <- function(path) {
    
    if (!quiet) {
      message("Processing: ", basename(path))
    }
    
    # Read the required fields as character, then select metropolitan municipalities.
    required <- c("ENT", "MUN", "SEXO", "PARENTESCO", "PERTE_INDIGENA", "EDAD",
                  "CONACT", "INGTRMEN", "FACTOR", "ESCOACUM", "NIVACAD", "ESCOLARI")
    raw <- vroom::vroom(
      path,
      col_types = vroom::cols(.default = "c"),
      col_select = tidyselect::matches(
        paste0("^(", paste(required, collapse = "|"), ")$"), ignore.case = TRUE),
      show_col_types = FALSE,
      delim = ",",
      trim_ws = TRUE,
      na = c("", " ", "NA", "999")
    ) %>%
      dplyr::rename_with(toupper) %>%
      dplyr::mutate(
        CVE_MUN = as.numeric(sprintf(
          "%02d%03d",
          as.numeric(ENT),
          as.numeric(MUN)
        )))
    if (!is.null(metro_codes)) {
      raw <- dplyr::filter(raw, CVE_MUN %in% metro_codes)
    }

    # Harmonize the selected records with the existing schooling and demographic rules.
    df <- raw %>%
      dplyr::mutate(
        women = as.numeric(SEXO == "3"),
        
        hh_head = as.numeric(PARENTESCO == "101"),
        hh_head_women = as.numeric(hh_head == 1 & women == 1),
        
        pi = as.numeric(PERTE_INDIGENA),
        indigena = dplyr::case_when(
          pi == 1 ~ 1,
          pi == 9 ~ NA_real_,
          TRUE    ~ 0
        ),
        
        edad_num = as.numeric(EDAD),
        adult    = as.numeric(edad_num >= 25),
        
        ca = as.numeric(CONACT),
        employed = as.numeric(ca %in% c(
          10, 20, 13, 14, 15, 16, 17, 18, 19
        )),
        
        ingtrmen = as.numeric(INGTRMEN),
        factor   = as.numeric(FACTOR)
      ) %>%
      harmonize_education_mx()
    
    # Keep analytical variables
    df %>%
      dplyr::select(
        CVE_MUN,
        FACTOR = factor,
        NIVACAD,
        ESCOLARI,
        ESCOACUM,
        escolaridad,
        no_education,
        high_school_incomplete,
        high_school_complete,
        college_incomplete,
        college_complete,
        graduate_educ,
        edu_level,
        employed,
        ingtrmen,
        edad = edad_num,
        adult,
        indigena,
        women,
        hh_head,
        hh_head_women
      )
  }
  
  # Validate file list
  file_list <- extract_index$file
  
  if (length(file_list) == 0) {
    stop("No files found in index.")
  }
  
  # Process all files
  all_census <- dplyr::bind_rows(lapply(file_list, process_mx_file))
  
  if (nrow(all_census) == 0) {
    warning("Resulting dataframe is empty. Check metro_codes.")
    return(NULL)
  }
  
  # Winsorize income on the individual file before collapsing.
  # Keep raw ingtrmen and expose a clean `income` column for deciling.
  all_census <- all_census %>%
    dplyr::mutate(income = .winsorize_income(ingtrmen))
  
  # Collapse adults to municipality level
  if (!quiet) {
    message("Collapsing to municipality level using adults 25+.")
  }
  
  collapse_data <- all_census %>%
    dplyr::filter(adult == 1) %>%
    dplyr::group_by(CVE_MUN) %>%
    dplyr::summarise(
      weight    = sum(FACTOR, na.rm = TRUE),
      n_records = dplyr::n(),

      # Adults who reported education. Everything education-related is measured over
      # this population, not over all adults, matching how income is handled below.
      pop_educ_known = sum(FACTOR * !is.na(escolaridad), na.rm = TRUE),

      education_mean = sum(escolaridad * FACTOR, na.rm = TRUE) / pop_educ_known,

      # Keep the raw (unwinsorized) income mean and add a winsorized one.
      ingtrmen = sum(ingtrmen * FACTOR, na.rm = TRUE) / weight,
      income_mean = sum(income * FACTOR, na.rm = TRUE) /
        sum(FACTOR * (!is.na(income)), na.rm = TRUE),

      count_no_ed   = sum(no_education * FACTOR, na.rm = TRUE),
      count_hs_inc  = sum(high_school_incomplete * FACTOR, na.rm = TRUE),
      count_hs_com  = sum(high_school_complete * FACTOR, na.rm = TRUE),
      count_col_inc = sum(college_incomplete * FACTOR, na.rm = TRUE),
      count_col_com = sum(college_complete * FACTOR, na.rm = TRUE),
      count_grad    = sum(graduate_educ * FACTOR, na.rm = TRUE),
      
      count_employed = sum(employed * FACTOR, na.rm = TRUE),
      count_women    = sum(women * FACTOR, na.rm = TRUE),
      count_indigena = sum(indigena * FACTOR, na.rm = TRUE),
      
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      # Education shares are over the reporting population, so the six sum to 1.
      share_no_ed_pop   = count_no_ed / pop_educ_known,
      share_hs_inc_pop  = count_hs_inc / pop_educ_known,
      share_hs_com_pop  = count_hs_com / pop_educ_known,
      share_col_inc_pop = count_col_inc / pop_educ_known,
      share_col_com_pop = count_col_com / pop_educ_known,
      share_grad_pop    = count_grad / pop_educ_known,

      share_employed_pop = count_employed / weight,
      share_women_pop    = count_women / weight,
      share_indigena_pop = count_indigena / weight
    )

  # INEGI names -> canonical schema; the mapping lives in cdmx_cfg$schema.
  sch <- cdmx_cfg$schema
  all_census    <- apply_canonical_names(all_census, sch$census_micro, sch$geo_level,
                                         sch$raw, sch$geo_id_width, quiet = quiet)
  collapse_data <- apply_canonical_names(collapse_data, sch$census_geo, sch$geo_level,
                                         geo_id_width = sch$geo_id_width, quiet = quiet)

  # Save outputs
  if (!quiet) {
    message("Saving processed Mexico census files.")
  }

  # Provenance rides in the Parquet key-value metadata; see write_canonical_parquet().
  cdmx_meta <- list(city_id = "cdmx_2020", census_year = 2020L,
                    geo_level = cdmx_cfg$schema$geo_level,
                    geo_id_source = "CVE_MUN")

  write_canonical_parquet(
    all_census, file.path(out_dir, "census_metro_individual_2020.parquet"),
    c(cdmx_meta, list(table_level = "micro")))

  write_canonical_parquet(
    collapse_data, file.path(out_dir, "collapse_metro_area_2020.parquet"),
    c(cdmx_meta, list(table_level = "geo")))
  
  if (!return_data) {
    return(c(
      individual = file.path(out_dir, "census_metro_individual_2020.parquet"),
      collapsed = file.path(out_dir, "collapse_metro_area_2020.parquet")))
  }
  return(list(individual = all_census, collapsed = collapse_data))
}


#' @param cfg City configuration; output roots are respected by every stage.
#' @param steps Offline stages; prerequisites run before selected stages.
#' @param inputs Named source paths grouped by stage, or NULL for configured sources.
#' @param quiet Suppress progress messages.
#' @return Named stage lists of all generated file paths.
cdmx_process <- function(
    cfg = cdmx_cfg,
    steps = c("geography", "stations_filter", "pollution_parquet", "census"),
    inputs = NULL, quiet = FALSE) {
  run_city_processing("cdmx", cfg, steps, inputs, quiet)
}

register_city("cdmx", cfg = cdmx_cfg,
              process = cdmx_process)
