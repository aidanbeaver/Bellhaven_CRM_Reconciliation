setwd(getwd())
rm(list = ls())
cat("\014")


# ============================================================
# BELLHAVEN SENIOR LIVING
# COMPLETE CRM RECONCILIATION PROJECT
# ============================================================

# INSTALL AND LOAD PACKAGES

packages <- c(
  "httr", "jsonlite", "rvest", "xml2",
  "dplyr", "stringr", "stringdist",
  "purrr", "tibble", "shiny", "DT",
  "DBI", "RSQLite", "digest", "lubridate"
)

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

invisible(lapply(packages, library, character.only = TRUE))


# CONFIGURATION

BASE_URL <- "https://analyst-assessment-production.up.railway.app"
API_URL <- paste0(BASE_URL, "/api/v1")
WEBSITE_URL <- BASE_URL

CRM_TOKEN <- Sys.getenv("CRM_TOKEN")

if (CRM_TOKEN == "") {
  stop("CRM_TOKEN is missing. Add it to ~/.Renviron and restart RStudio.")
}

DATA_DIR <- "data"
dir.create(DATA_DIR, showWarnings = FALSE)

DB_FILE <- file.path(DATA_DIR, "bellhaven_state.sqlite")
WEBSITE_FILE <- file.path(DATA_DIR, "website_locations.csv")
CRM_FILE <- file.path(DATA_DIR, "crm_accounts.csv")
PROPOSAL_FILE <- file.path(DATA_DIR, "proposals.csv")


# DATABASE

db <- dbConnect(SQLite(), DB_FILE)

dbExecute(db, "
CREATE TABLE IF NOT EXISTS decisions (
  fingerprint TEXT PRIMARY KEY,
  decision TEXT NOT NULL,
  decided_at TEXT NOT NULL
)
")

dbExecute(db, "
CREATE TABLE IF NOT EXISTS proposals (
  fingerprint TEXT PRIMARY KEY,
  proposal_type TEXT,
  account_id TEXT,
  account_name TEXT,
  website_name TEXT,
  classification TEXT,
  evidence TEXT,
  changes TEXT,
  decision TEXT DEFAULT 'Pending',
  created_at TEXT
)
")


# API FUNCTIONS

api_headers <- function() {
  add_headers(
    Authorization = paste("Bearer", CRM_TOKEN),
    Accept = "application/json",
    `Content-Type` = "application/json"
  )
}

api_get <- function(endpoint, query = list()) {
  
  response <- GET(
    paste0(API_URL, "/", endpoint),
    api_headers(),
    query = query,
    timeout(30)
  )
  
  if (http_error(response)) {
    stop(
      "API GET error: ",
      status_code(response),
      " ",
      content(response, as = "text")
    )
  }
  
  fromJSON(
    content(response, as = "text", encoding = "UTF-8"),
    simplifyVector = FALSE
  )
}

api_post <- function(endpoint, body) {
  
  response <- POST(
    paste0(API_URL, "/", endpoint),
    api_headers(),
    body = body,
    encode = "json",
    timeout(30)
  )
  
  if (http_error(response)) {
    stop(
      "API POST error: ",
      status_code(response),
      " ",
      content(response, as = "text")
    )
  }
  
  content(response, as = "parsed", simplifyVector = FALSE)
}

api_patch <- function(endpoint, body) {
  
  response <- PATCH(
    paste0(API_URL, "/", endpoint),
    api_headers(),
    body = body,
    encode = "json",
    timeout(30)
  )
  
  if (http_error(response)) {
    stop(
      "API PATCH error: ",
      status_code(response),
      " ",
      content(response, as = "text")
    )
  }
  
  content(response, as = "parsed", simplifyVector = FALSE)
}


# API DOCUMENTATION INSPECTION

inspect_api <- function() {
  
  urls <- c(
    paste0(BASE_URL, "/openapi.json"),
    paste0(BASE_URL, "/api/v1/openapi.json")
  )
  
  for (url in urls) {
    
    response <- tryCatch(
      GET(url, timeout(20)),
      error = function(e) NULL
    )
    
    if (!is.null(response) && status_code(response) == 200) {
      
      schema <- fromJSON(
        content(response, as = "text"),
        simplifyVector = FALSE
      )
      
      writeLines(
        toJSON(schema, auto_unbox = TRUE, pretty = TRUE),
        file.path(DATA_DIR, "api_schema.json")
      )
      
      cat("\nAPI endpoints:\n")
      print(names(schema$paths))
      
      return(schema)
    }
  }
  
  cat("OpenAPI schema not found. Check /api/docs manually.\n")
  
  NULL
}


# EXTRACT API RECORDS

extract_records <- function(response) {
  
  if (is.data.frame(response)) {
    return(response)
  }
  
  if (!is.list(response)) {
    stop("Unexpected API response format.")
  }
  
  possible_keys <- c(
    "accounts", "items", "results", "data", "records"
  )
  
  for (key in possible_keys) {
    if (!is.null(response[[key]]) &&
        is.list(response[[key]])) {
      return(response[[key]])
    }
  }
  
  if (length(response) > 0 &&
      is.list(response[[1]])) {
    return(response)
  }
  
  stop("Could not identify CRM account records.")
}


# RETRIEVE CRM ACCOUNTS


get_crm_accounts <- function() {
  
  message("Retrieving CRM accounts...")
  
  # Retrieve CRM response
  response <- api_get("accounts")
  
  # Extract account records from the data field
  if (is.null(response$data)) {
    stop("CRM response does not contain account data.")
  }
  
  # Convert the list of accounts into a data frame
  accounts <- if (is.data.frame(response$data)) {
    response$data
  } else {
    do.call(
      rbind,
      lapply(response$data, function(x) {
        as.data.frame(x, stringsAsFactors = FALSE)
      })
    )
  }
  
  # CRM uses account_id instead of id
  if ("account_id" %in% names(accounts) &&
      !"id" %in% names(accounts)) {
    accounts$id <- accounts$account_id
  }
  
  # Verify required fields
  required_fields <- c("id", "name")
  
  missing_fields <- setdiff(
    required_fields,
    names(accounts)
  )
  
  if (length(missing_fields) > 0) {
    stop(
      paste(
        "Missing required CRM fields:",
        paste(missing_fields, collapse = ", ")
      )
    )
  }
  
  message(
    "Successfully retrieved ",
    nrow(accounts),
    " CRM accounts."
  )
  
  return(accounts)
}

  
  cat("\nRetrieving CRM accounts...\n")
  
  response <- api_get("accounts")
  
  records <- extract_records(response)
  
  if (!is.null(response$total_pages)) {
    
    total_pages <- as.integer(response$total_pages)
    
    if (total_pages > 1) {
      
      for (page in 2:total_pages) {
        
        page_response <- api_get(
          "accounts",
          query = list(page = page)
        )
        
        records <- c(
          records,
          extract_records(page_response)
        )
      }
    }
  }
  
  accounts <- bind_rows(
    lapply(records, as_tibble)
  )
  
  if (nrow(accounts) == 0) {
    stop("No CRM accounts found.")
  }
  
  required <- c("id", "name", "parent_id")
  
  missing <- setdiff(required, names(accounts))
  
  if (length(missing) > 0) {
    stop(
      "Missing required CRM fields: ",
      paste(missing, collapse = ", ")
    )
  }
  
  write.csv(accounts, CRM_FILE, row.names = FALSE)
  
  cat("CRM accounts retrieved:", nrow(accounts), "\n")
  
  accounts
}


# WEBSITE SCRAPER

get_community_links <- function(page_url) {
  
  page <- read_html(page_url)
  
  links <- page %>%
    html_elements("a[href]")
  
  tibble(
    name = str_squish(html_text2(links)),
    href = html_attr(links, "href")
  ) %>%
    filter(
      !is.na(href),
      str_detect(href, "/communities/"),
      name != ""
    ) %>%
    distinct(href, .keep_all = TRUE)
}


scrape_community_detail <- function(url, directory_name = NA_character_) {
  
  page <- tryCatch(
    read_html(url),
    error = function(e) NULL
  )
  
  if (is.null(page)) {
    warning("Unable to retrieve: ", url)
    return(NULL)
  }
  
  lines <- page %>%
    html_elements("h1, h2, h3, p, li, address") %>%
    html_text2() %>%
    str_squish()
  
  lines <- lines[lines != ""]
  
  heading <- page %>%
    html_element("h1") %>%
    html_text2()
  
  if (length(heading) == 0 ||
      is.na(heading) ||
      heading == "") {
    heading <- directory_name
  }
  
  full_text <- paste(lines, collapse = " ")
  
  zip_match <- str_extract(
    full_text,
    "\\b\\d{5}(?:-\\d{4})?\\b"
  )
  
  city_state <- lines[
    str_detect(lines, ",\\s*[A-Z]{2}\\b")
  ]
  
  city <- NA_character_
  state <- NA_character_
  
  if (length(city_state) > 0) {
    
    match <- str_match(
      city_state[1],
      "^(.+?),\\s*([A-Z]{2})\\b"
    )
    
    if (!is.na(match[1, 2])) {
      city <- str_trim(match[1, 2])
      state <- match[1, 3]
    }
  }
  
  address_candidates <- lines[
    str_detect(lines, "^\\d+\\s+.+")
  ]
  
  address <- if (length(address_candidates) > 0) {
    address_candidates[1]
  } else {
    NA_character_
  }
  
  care_patterns <- c(
    "Assisted Living",
    "Memory Support",
    "Memory Care",
    "Short-Term Rehabilitation",
    "Rehabilitation",
    "Skilled Nursing",
    "Nursing"
  )
  
  care <- care_patterns[
    vapply(
      care_patterns,
      function(pattern) {
        str_detect(
          str_to_lower(full_text),
          fixed(str_to_lower(pattern))
        )
      },
      logical(1)
    )
  ]
  
  tibble(
    name = str_squish(heading),
    address = address,
    city = city,
    state = state,
    zip = zip_match,
    care_offerings = paste(unique(care), collapse = "; "),
    website_url = url,
    scraped_at = as.character(Sys.time())
  )
}


scrape_bellhaven <- function(max_pages = 10) {
  
  cat("\nStarting website scraper...\n")
  
  all_links <- tibble(
    name = character(),
    href = character()
  )
  
  for (page_number in seq_len(max_pages)) {
    
    page_url <- if (page_number == 1) {
      paste0(WEBSITE_URL, "/communities")
    } else {
      paste0(
        WEBSITE_URL,
        "/communities?page=",
        page_number
      )
    }
    
    links <- tryCatch(
      get_community_links(page_url),
      error = function(e) tibble(
        name = character(),
        href = character()
      )
    )
    
    if (nrow(links) == 0) {
      break
    }
    
    all_links <- bind_rows(
      all_links,
      links
    ) %>%
      distinct(href, .keep_all = TRUE)
  }
  
  homepage_links <- tryCatch(
    get_community_links(WEBSITE_URL),
    error = function(e) tibble(
      name = character(),
      href = character()
    )
  )
  
  all_links <- bind_rows(
    all_links,
    homepage_links
  ) %>%
    distinct(href, .keep_all = TRUE)
  
  if (nrow(all_links) == 0) {
    stop(
      "No community links found. Inspect the website HTML ",
      "and update the scraper selectors."
    )
  }
  
  cat("Community pages found:", nrow(all_links), "\n")
  
  locations <- map_dfr(
    seq_len(nrow(all_links)),
    function(i) {
      
      href <- all_links$href[i]
      
      detail_url <- if (str_detect(href, "^https?://")) {
        href
      } else {
        paste0(
          BASE_URL,
          if (str_starts(href, "/")) "" else "/",
          href
        )
      }
      
      scrape_community_detail(
        detail_url,
        all_links$name[i]
      )
    }
  )
  
  locations <- locations %>%
    filter(!is.na(name), name != "") %>%
    distinct(website_url, .keep_all = TRUE)
  
  write.csv(
    locations,
    WEBSITE_FILE,
    row.names = FALSE
  )
  
  cat("Website locations scraped:", nrow(locations), "\n")
  
  locations
}


# NORMALIZATION

normalize_name <- function(x) {
  
  x <- ifelse(is.na(x), "", x)
  
  x %>%
    str_to_lower() %>%
    str_replace_all("&", " and ") %>%
    str_replace_all("\\b(the|of|at)\\b", " ") %>%
    str_replace_all("[^a-z0-9]", " ") %>%
    str_squish()
}

normalize_city <- function(x) {
  
  x <- ifelse(is.na(x), "", x)
  
  str_to_lower(str_squish(x))
}


# IDENTIFY BELLHAVEN PARENT

identify_bellhaven_parent <- function(accounts) {
  
  parent <- accounts %>%
    filter(
      str_to_lower(str_squish(name)) ==
        "bellhaven senior living"
    )
  
  if (nrow(parent) != 1) {
    stop(
      "Could not uniquely identify Bellhaven Senior Living parent account."
    )
  }
  
  as.character(parent$id[1])
}


# MATCHING ENGINE

match_location <- function(location, accounts, parent_id) {
  
  website_name <- normalize_name(location$name)
  website_city <- normalize_city(location$city)
  
  candidates <- accounts %>%
    mutate(
      account_id = as.character(id),
      normalized_name = normalize_name(name),
      normalized_city = if ("city" %in% names(accounts)) {
        normalize_city(city)
      } else {
        ""
      },
      name_similarity = stringsim(
        website_name,
        normalized_name,
        method = "jw"
      ),
      same_city = website_city != "" &
        normalized_city != "" &
        website_city == normalized_city,
      is_bellhaven_child =
        !is.na(parent_id) &
        as.character(.data$parent_id) == parent_id
    ) %>%
    mutate(
      score = name_similarity +
        ifelse(same_city, 0.15, 0)
    ) %>%
    arrange(desc(score))
  
  best <- candidates[1, ]
  
  score <- best$score
  
  evidence <- paste0(
    "Website: ", location$name,
    " | CRM: ", best$name,
    " | City: ", location$city,
    " | Similarity: ", round(score, 3),
    " | Correct parent: ", best$is_bellhaven_child
  )
  
  if (score >= 0.96 && best$is_bellhaven_child) {
    classification <- "CONFIDENT_MATCH"
  } else if (score >= 0.82) {
    classification <- "NEEDS_FIX"
  } else {
    classification <- "NEW_LOCATION"
  }
  
  list(
    account = best,
    classification = classification,
    score = score,
    evidence = evidence
  )
}


# PROPOSAL FINGERPRINTING

create_fingerprint <- function(proposal) {
  
  digest(
    toJSON(
      proposal,
      auto_unbox = TRUE,
      null = "null"
    ),
    algo = "sha256"
  )
}


already_decided <- function(fingerprint) {
  
  result <- dbGetQuery(
    db,
    "SELECT fingerprint FROM decisions WHERE fingerprint = ?",
    params = list(fingerprint)
  )
  
  nrow(result) > 0
}


save_proposal <- function(proposal) {
  
  fingerprint <- create_fingerprint(proposal)
  
  if (already_decided(fingerprint)) {
    return(FALSE)
  }
  
  existing <- dbGetQuery(
    db,
    "SELECT fingerprint FROM proposals WHERE fingerprint = ?",
    params = list(fingerprint)
  )
  
  if (nrow(existing) > 0) {
    return(FALSE)
  }
  
  dbExecute(
    db,
    "
    INSERT INTO proposals (
      fingerprint,
      proposal_type,
      account_id,
      account_name,
      website_name,
      classification,
      evidence,
      changes,
      decision,
      created_at
    )
    VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
    ",
    params = list(
      fingerprint,
      proposal$proposal_type,
      proposal$account_id,
      proposal$account_name,
      proposal$website_name,
      proposal$classification,
      proposal$evidence,
      toJSON(
        proposal$changes,
        auto_unbox = TRUE,
        null = "null"
      ),
      "Pending",
      as.character(Sys.time())
    )
  )
  
  TRUE
}


# MAIN RECONCILIATION ENGINE

run_reconciliation <- function() {
  
  cat("\n====================================\n")
  cat("BELLHAVEN CRM RECONCILIATION\n")
  cat("====================================\n")
  
  inspect_api()
  
  locations <- scrape_bellhaven()
  
  accounts <- get_crm_accounts()
  
  print("CRM API RESPONSE:")
  print(httr::status_code(response))
  print(httr::content(response, as = "text", encoding = "UTF-8"))
  
  parent_id <- identify_bellhaven_parent(accounts)
  
  proposals <- list()
  
  # MATCH WEBSITE LOCATIONS
  
  for (i in seq_len(nrow(locations))) {
    
    location <- locations[i, ]
    
    match <- match_location(
      location,
      accounts,
      parent_id
    )
    
    account <- match$account
    
    classification <- match$classification
    
    changes <- list()
    
    proposal_type <- classification
    
    account_id <- as.character(account$id)
    
    account_name <- as.character(account$name)
    
    if (classification == "CONFIDENT_MATCH") {
      next
    }
    
    if (classification == "NEEDS_FIX") {
      
      if (normalize_name(location$name) !=
          normalize_name(account$name)) {
        changes$name <- location$name
      }
      
      if (!isTRUE(account$is_bellhaven_child)) {
        changes$parent_id <- parent_id
      }
      
      for (field in c("address", "city", "state", "zip")) {
        
        if (field %in% names(accounts) &&
            !is.na(location[[field]]) &&
            location[[field]] != "" &&
            !is.na(account[[field]]) &&
            as.character(location[[field]]) !=
            as.character(account[[field]])) {
          
          changes[[field]] <- location[[field]]
        }
      }
      
      if (length(changes) == 0) {
        next
      }
    }
    
    if (classification == "NEW_LOCATION") {
      
      changes <- list(
        name = location$name,
        parent_id = parent_id,
        status = "Active",
        notes = paste(
          "Proposed from Bellhaven website.",
          "Website:", location$website_url,
          "Care offerings:", location$care_offerings
        )
      )
      
      proposal_type <- "CREATE_ACCOUNT"
      
      account_id <- NA_character_
      account_name <- NA_character_
    }
    
    proposal <- list(
      proposal_type = proposal_type,
      account_id = account_id,
      account_name = account_name,
      website_name = location$name,
      classification = classification,
      evidence = match$evidence,
      changes = changes
    )
    
    proposals[[length(proposals) + 1]] <- proposal
  }
  
  
  # IDENTIFY STALE BELLHAVEN ACCOUNTS
  
  bellhaven_accounts <- accounts %>%
    filter(
      !is.na(parent_id),
      as.character(parent_id) == !!parent_id
    )
  
  website_names <- normalize_name(locations$name)
  
  for (i in seq_len(nrow(bellhaven_accounts))) {
    
    account <- bellhaven_accounts[i, ]
    
    if (normalize_name(account$name) %in% website_names) {
      next
    }
    
    proposal <- list(
      proposal_type = "STALE_ACCOUNT_REVIEW",
      account_id = as.character(account$id),
      account_name = as.character(account$name),
      website_name = NA_character_,
      classification = "NOT_ON_WEBSITE",
      evidence = paste(
        "CRM account is linked to Bellhaven but does not",
        "appear in the current website directory.",
        "Manual ownership verification required."
      ),
      changes = list(
        status = "Needs Review",
        notes = paste(
          "Flagged during Bellhaven reconciliation.",
          "Not currently listed on the official website.",
          "Ownership requires manual verification."
        )
      )
    )
    
    proposals[[length(proposals) + 1]] <- proposal
  }
  
  
  # DUPLICATE DETECTION
  
  if ("city" %in% names(bellhaven_accounts)) {
    
    duplicate_groups <- bellhaven_accounts %>%
      mutate(
        normalized_name = normalize_name(name),
        normalized_city = normalize_city(city)
      ) %>%
      group_by(normalized_name, normalized_city) %>%
      filter(
        n() > 1,
        normalized_name != "",
        normalized_city != ""
      ) %>%
      ungroup()
    
    if (nrow(duplicate_groups) > 0) {
      
      duplicate_clusters <- duplicate_groups %>%
        group_by(normalized_name, normalized_city) %>%
        group_split()
      
      for (cluster in duplicate_clusters) {
        
        active <- if ("status" %in% names(cluster)) {
          which(str_to_lower(cluster$status) == "active")
        } else {
          integer(0)
        }
        
        survivor_index <- if (length(active) > 0) {
          active[1]
        } else {
          1
        }
        
        survivor <- cluster[survivor_index, ]
        
        losers <- cluster[-survivor_index, ]
        
        if (nrow(losers) == 0) next
        
        for (i in seq_len(nrow(losers))) {
          
          loser <- losers[i, ]
          
          proposal <- list(
            proposal_type = "DUPLICATE_ACCOUNT",
            account_id = as.character(loser$id),
            account_name = as.character(loser$name),
            website_name = NA_character_,
            classification = "DUPLICATE",
            evidence = paste(
              "Potential duplicate.",
              "Surviving account:", survivor$name,
              "| Survivor ID:", survivor$id,
              "| Matching city:", loser$city
            ),
            changes = list(
              duplicate_of_account = as.character(survivor$id),
              status = "Inactive",
              notes = paste(
                "Potential duplicate of account",
                survivor$id,
                "-", survivor$name,
                ". Flagged during Bellhaven reconciliation."
              )
            )
          )
          
          proposals[[length(proposals) + 1]] <- proposal
        }
      }
    }
  }
  
  
  # SAVE PROPOSALS
  
  new_count <- 0
  
  for (proposal in proposals) {
    
    if (save_proposal(proposal)) {
      new_count <- new_count + 1
    }
  }
  
  cat("\nReconciliation complete.\n")
  cat("Website locations:", nrow(locations), "\n")
  cat("CRM accounts:", nrow(accounts), "\n")
  cat("New proposals:", new_count, "\n")
  
  invisible(proposals)
}


# REVIEW QUEUE

get_pending_proposals <- function() {
  
  dbGetQuery(
    db,
    "
    SELECT *
    FROM proposals
    WHERE decision = 'Pending'
    ORDER BY created_at DESC
    "
  )
}


# APPLY APPROVED PROPOSALS

apply_proposal <- function(proposal) {
  
  changes <- fromJSON(
    proposal$changes,
    simplifyVector = FALSE
  )
  
  type <- proposal$proposal_type
  
  if (type %in% c(
    "NEEDS_FIX",
    "CONFIDENT_MATCH",
    "STALE_ACCOUNT_REVIEW",
    "DUPLICATE_ACCOUNT"
  )) {
    
    return(
      api_patch(
        paste0(
          "accounts/",
          URLencode(proposal$account_id, reserved = TRUE)
        ),
        changes
      )
    )
  }
  
  if (type == "CREATE_ACCOUNT") {
    
    return(
      api_post("accounts", changes)
    )
  }
  
  stop("Unsupported proposal type: ", type)
}


# APPROVE AND REJECT

record_decision <- function(fingerprint, decision) {
  
  dbExecute(
    db,
    "
    INSERT OR REPLACE INTO decisions
    (fingerprint, decision, decided_at)
    VALUES (?, ?, ?)
    ",
    params = list(
      fingerprint,
      decision,
      as.character(Sys.time())
    )
  )
  
  dbExecute(
    db,
    "
    UPDATE proposals
    SET decision = ?
    WHERE fingerprint = ?
    ",
    params = list(decision, fingerprint)
  )
}


approve_proposal <- function(fingerprint) {
  
  proposal <- dbGetQuery(
    db,
    "
    SELECT *
    FROM proposals
    WHERE fingerprint = ?
    AND decision = 'Pending'
    ",
    params = list(fingerprint)
  )
  
  if (nrow(proposal) != 1) {
    stop("Proposal is no longer pending.")
  }
  
  # API write happens only after approval.
  
  result <- apply_proposal(proposal)
  
  # Record approval only after successful API response.
  
  record_decision(fingerprint, "Approved")
  
  cat("Proposal successfully approved and applied.\n")
  
  result
}


reject_proposal <- function(fingerprint) {
  
  proposal <- dbGetQuery(
    db,
    "
    SELECT fingerprint
    FROM proposals
    WHERE fingerprint = ?
    AND decision = 'Pending'
    ",
    params = list(fingerprint)
  )
  
  if (nrow(proposal) != 1) {
    stop("Proposal is no longer pending.")
  }
  
  record_decision(fingerprint, "Rejected")
  
  cat("Proposal rejected.\n")
  
  invisible(TRUE)
}


# SHINY REVIEW APPLICATION

run_review_app <- function() {
  
  ui <- fluidPage(
    
    titlePanel(
      "Bellhaven CRM Reconciliation Review"
    ),
    
    h4(
      "Review and approve proposed CRM changes."
    ),
    
    fluidRow(
      
      column(
        4,
        wellPanel(
          h4("Review Summary"),
          textOutput("pending_count"),
          textOutput("approved_count"),
          textOutput("rejected_count")
        )
      ),
      
      column(
        8,
        wellPanel(
          h4("Approval Rules"),
          p("No CRM changes occur without explicit approval."),
          p("Review the supporting evidence before approving.")
        )
      )
    ),
    
    hr(),
    
    h3("Pending Proposals"),
    
    DTOutput("proposal_table"),
    
    hr(),
    
    h3("Supporting Evidence"),
    
    verbatimTextOutput("evidence"),
    
    h4("Proposed Changes"),
    
    verbatimTextOutput("changes"),
    
    fluidRow(
      
      column(
        6,
        actionButton(
          "approve",
          "Approve & Apply to CRM",
          class = "btn-success"
        )
      ),
      
      column(
        6,
        actionButton(
          "reject",
          "Reject Proposal",
          class = "btn-danger"
        )
      )
    ),
    
    hr(),
    
    textOutput("result")
  )
  
  
  server <- function(input, output, session) {
    
    refresh <- reactiveVal(0)
    
    selected <- reactive({
      
      refresh()
      
      get_pending_proposals()
    })
    
    
    output$proposal_table <- renderDT({
      
      data <- selected()
      
      if (nrow(data) == 0) {
        
        return(
          datatable(
            data.frame(Message = "No pending proposals.")
          )
        )
      }
      
      display <- data %>%
        select(
          fingerprint,
          proposal_type,
          account_name,
          website_name,
          classification,
          evidence,
          created_at
        )
      
      datatable(
        display,
        selection = "single",
        rownames = FALSE,
        options = list(
          pageLength = 10,
          scrollX = TRUE
        )
      )
    })
    
    
    current_proposal <- reactive({
      
      data <- selected()
      
      if (nrow(data) == 0) {
        return(NULL)
      }
      
      selected_row <- input$proposal_table_rows_selected
      
      if (length(selected_row) == 0) {
        return(NULL)
      }
      
      data[selected_row, , drop = FALSE]
    })
    
    
    output$evidence <- renderText({
      
      proposal <- current_proposal()
      
      if (is.null(proposal)) {
        return("Select a proposal to view evidence.")
      }
      
      proposal$evidence
    })
    
    
    output$changes <- renderText({
      
      proposal <- current_proposal()
      
      if (is.null(proposal)) {
        return("")
      }
      
      proposal$changes
    })
    
    
    output$pending_count <- renderText({
      
      paste(
        "Pending:",
        nrow(get_pending_proposals())
      )
    })
    
    
    output$approved_count <- renderText({
      
      count <- dbGetQuery(
        db,
        "
        SELECT COUNT(*) AS n
        FROM proposals
        WHERE decision = 'Approved'
        "
      )$n
      
      paste("Approved:", count)
    })
    
    
    output$rejected_count <- renderText({
      
      count <- dbGetQuery(
        db,
        "
        SELECT COUNT(*) AS n
        FROM proposals
        WHERE decision = 'Rejected'
        "
      )$n
      
      paste("Rejected:", count)
    })
    
    
    observeEvent(input$approve, {
      
      proposal <- current_proposal()
      
      if (is.null(proposal)) {
        output$result <- renderText("Select a proposal first.")
        return()
      }
      
      tryCatch({
        
        approve_proposal(proposal$fingerprint)
        
        output$result <- renderText(
          "SUCCESS: CRM changes applied."
        )
        
        refresh(refresh() + 1)
        
      }, error = function(e) {
        
        output$result <- renderText(
          paste("API ERROR:", conditionMessage(e))
        )
      })
    })
    
    
    observeEvent(input$reject, {
      
      proposal <- current_proposal()
      
      if (is.null(proposal)) {
        output$result <- renderText("Select a proposal first.")
        return()
      }
      
      tryCatch({
        
        reject_proposal(proposal$fingerprint)
        
        output$result <- renderText(
          "Proposal rejected successfully."
        )
        
        refresh(refresh() + 1)
        
      }, error = function(e) {
        
        output$result <- renderText(
          paste("ERROR:", conditionMessage(e))
        )
      })
    })
  }
  
  shinyApp(ui, server)
}


# EXPORT AUDIT REPORT

export_audit_report <- function() {
  
  report <- dbGetQuery(
    db,
    "
    SELECT *
    FROM proposals
    ORDER BY created_at DESC
    "
  )
  
  write.csv(
    report,
    PROPOSAL_FILE,
    row.names = FALSE
  )
  
  cat("Audit report exported:", PROPOSAL_FILE, "\n")
  
  invisible(report)
}


# MAIN EXECUTION

args <- commandArgs(trailingOnly = TRUE)

if (length(args) == 0) {
  args <- "sync"
}

if ("sync" %in% args) {
  
  run_reconciliation()
  
  export_audit_report()
}

if ("review" %in% args) {
  
  run_review_app()
}

if ("report" %in% args) {
  
  print(
    dbGetQuery(
      db,
      "SELECT * FROM proposals ORDER BY created_at DESC"
    )
  )
}

cat("\nBellhaven CRM pipeline finished.\n")

# Running the Project
source("bellhaven_pipeline.R")

# Opens the review application
run_review_app()

#export decisions
export_audit_report()
