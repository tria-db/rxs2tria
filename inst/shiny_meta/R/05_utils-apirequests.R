## DATASET SERVER: API reqeusts -----

# helper to create a numbered list of authors for modal dialog with checkboxes
get_author_choices <- function(author_df){
  cb_names <- paste0("Author Nr. ", author_df$author_nr, ": ",
                     author_df$last_name, ", ",
                     author_df$first_name)
  cb_names <- gsub(": ,", ": [last name],", cb_names)
  cb_names <- gsub(", $", ", [first name]", cb_names)
  cb_vals <- rownames(author_df)

  return(stats::setNames(cb_vals, cb_names))
}

# choices of existing related works (row index), labelled by truncated citation
get_relres_choices <- function(relres_df) {
  if (is.null(relres_df) || nrow(relres_df) == 0) return(character(0))
  cit <- dplyr::coalesce(relres_df$citation, "[no citation]")
  cit <- ifelse(nchar(cit) > 60, paste0(substr(cit, 1, 60), "..."), cit)
  stats::setNames(as.character(seq_len(nrow(relres_df))),
                  paste0("Row ", seq_len(nrow(relres_df)), ": ", cit))
}

get_funding_choices <- function(funding_df){
  cb_names <- paste0("Funding Inst. Nr. ", rownames(funding_df))
  cb_vals <- rownames(funding_df)

  return(stats::setNames(cb_vals, cb_names))
}

# perform an API request; on failure (HTTP error, timeout) notify and return NULL
perform_api_request <- function(req, service) {
  tryCatch(
    httr2::req_perform(req),
    error = function(e) {
      shiny::showNotification(
        paste0(service, " request failed: ", cli::ansi_strip(conditionMessage(e)), " Try again."),
        type = "error", duration = 15)
      NULL
    }
  )
}

ror_api_request <- function(search_string, country_code){
  search_url <- sprintf(
    'https://api.ror.org/v2/organizations?query=%s&filter=country.country_code:%s',
    URLencode(search_string), country_code)
  safe_block({
    ror_resp <- httr2::request(search_url) |>
      httr2::req_timeout(30) |>
      perform_api_request("ROR")
    if (is.null(ror_resp)) return(NULL)

    ror_data <- httr2::resp_body_json(ror_resp, simplifyVector = TRUE)

    if (ror_data$number_of_results == 0) {
      shiny::showNotification("No ROR results found. Try again.", type = "warning")
      return(NULL)
    }

    # get the names (assuming that there is always exactly one ror_display name)
    res_names <- ror_data$items$names |>
      dplyr::bind_rows() |>
      dplyr::filter(grepl('ror_display', types)) |>
      dplyr::rename(Name = value) |>
      dplyr::select(Name)

    # get the locations
    res_locs <- ror_data$items$locations |>
      purrr::map(\(x) x[1, ]) |>
      dplyr::bind_rows() |>
      dplyr::pull(geonames_details) |>
      dplyr::bind_rows() |>
      tidyr::unite(col = 'Location', name, country_name, sep = ', ', remove = FALSE) |>
      dplyr::rename(city = name) |>
      dplyr::select(Location, country_code, city)

    # get the ror ids and corresponding hyperlinks
    cbind(res_names, res_locs) |>
      dplyr::mutate(
        RORID = gsub('https://ror.org/', '', ror_data$items$id),
        Link = paste0("<a href='",ror_data$items$id,"' target='_blank'>",ror_data$items$id,"</a>")
      )
  },
  err_title = "ROR API Request Error", err_message = "An error occurred while querying ROR:", propagate_err = FALSE
  )
}



orcid_api_request <- function(search_string = NULL, last_name = NULL, first_name = NULL){
  # EITHER query by search string
  if (!is.null(search_string)) {
    # query either orcid or by names, depending on the format of the search_string
    if (grepl("^[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9X]$", search_string)) {
      # query by orcid
      query <- sprintf('?q=orcid:%s',search_string)
    } else {
      # query by names
      search_terms <- URLencode(gsub(" ", "+AND+", search_string))
      query <- sprintf('?q=given-and-family-names:(%s)+OR+other-names:(%s)',
                       search_terms, search_terms)
    }

    # OR query by first and last names explicitly
  } else if (!(is.null(last_name) || last_name == "" || is.na(last_name)) ||
             !(is.null(first_name) || first_name == "" || is.na(first_name))) {

    query_ln <- ifelse(!(is.null(last_name) || last_name == "" || is.na(last_name)),
                       sprintf('(family-name:(%s))', URLencode(gsub(" ", "+AND+", last_name))),
                       "")
    query_fn <- ifelse(!(is.null(first_name) || first_name == "" || is.na(first_name)),
                       sprintf('(given-names:(%s))', URLencode(gsub(" ", "+AND+", first_name))),
                       "")
    query <- paste0('?q=', query_ln, ifelse(nchar(query_ln)>0&&nchar(query_fn)>0, '+AND+', ""), query_fn)

  } else {
    # no valid search terms provided, abort
    # showNotification("Could not generate query. Provide either search_string or last_name, first_name arguments.", type = "error")
    return(NULL)
  }

  search_url <- paste0(
    'https://pub.orcid.org/v3.0/csv-search/', query,
    '&fl=family-name,given-names,email,orcid,current-institution-affiliation-name,other-names', # the fields we want
    '&rows=50') # limit to 50 results

  safe_block({
    orcid_resp <- httr2::request(search_url) |>
      httr2::req_headers(Accept = "text/csv") |>
      httr2::req_timeout(30) |>
      perform_api_request("ORCID")
    if (is.null(orcid_resp)) return(NULL)

    # read all columns as character (consistent types for bind_rows of multiple results)
    orcid_data <- utils::read.csv(
      text = httr2::resp_body_string(orcid_resp),
      colClasses = "character")

    if (nrow(orcid_data) == 0) {
      shiny::showNotification("No ORCID results found. Try again.", type = "message")
      return(NULL)
    }

    orcid_data |>
      dplyr::rename(
        last_name = 'family.name',
        first_name = 'given.names',
        orcid_id = 'orcid',
        org_name = 'current.institution.affiliation.name',
        other_names = 'other.names') |>
      # multiple values are separated by ",", commas within a value are escaped as "\,"
      # only use the first entry for email and affiliation
      tidyr::separate(email, into = c("email"), sep = "(?<!\\\\),", extra = "drop") |>
      tidyr::separate(org_name, into = c("org_name"), sep = "(?<!\\\\),", extra = "drop") |>
      dplyr::mutate(
        dplyr::across(c(email, org_name, other_names), \(x) gsub("\\,", ",", x, fixed = TRUE)),
        # create orcid hyperlinks
        orcid = paste0("<a href='https://orcid.org/", orcid_id, "' target='_blank'>",orcid_id,"</a>"))
  },
  err_title = "ORCID API Request Error", err_message = "An error occurred while querying ORCID:", propagate_err = FALSE
  )
}

doi_api_request <- function(doi_search_string) {
  # cf. https://stackoverflow.com/questions/27910/finding-a-doi-in-a-document-or-page
  doi_pattern <- "10[.][0-9]{4,9}(?:[.][0-9]+)*/[-._;:/()\\[\\]<>A-Za-z0-9]+"
  clean_doi <- stringr::str_extract(doi_search_string, doi_pattern)

  safe_block({
    if (is.na(clean_doi)) {
      warning("Invalid DOI format. Please check the DOI.")
      return(NULL)
    }
    # content negotiation via doi.org, redirects to the registration agency
    doi_resp <- httr2::request(paste0("https://doi.org/", URLencode(clean_doi))) |>
      httr2::req_headers(Accept = "text/x-bibliography; style=apa; locale=en-US") |>
      httr2::req_timeout(30) |>
      perform_api_request("DOI")
    if (is.null(doi_resp)) return(NULL)

    doi_content <- trimws(httr2::resp_body_string(doi_resp))

    tibble::tibble(doi = clean_doi, citation = doi_content)
  },
  err_title = "DOI API Request Error", err_message = "An error occurred while resolving the DOI:", propagate_err = FALSE
  )
}
