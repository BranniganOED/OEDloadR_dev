# Catalog discovery and request selection for QualityInfo data workbooks.

data_title_key <- function(x) {
  x |>
    as.character() |>
    str_replace_all("&amp;", " and ") |>
    str_replace_all("&", " and ") |>
    stringr::str_to_lower() |>
    str_replace_all("\\.xlsx$", "") |>
    str_replace_all("[^a-z0-9]+", "") |>
    stringr::str_replace("xlsx$", "")
}

data_title_family_key <- function(x) {
  x |>
    as.character() |>
    stringr::str_replace_all("\\b(?:19|20)[0-9]{2}\\b", " ") |>
    data_title_key()
}

data_html_decode <- function(x) {
  x |>
    str_replace_all("&amp;", "&") |>
    str_replace_all("&nbsp;", " ") |>
    str_replace_all("&#39;", "'") |>
    str_replace_all("&quot;", "\"") |>
    str_replace_all("\\s+", " ") |>
    stringr::str_squish()
}

oed_data_category_lookup <- function() {
  tibble::tibble(
    category_key = c(
      "industry_projections",
      "occupational_wage_information",
      "agricultural_employment",
      "occupational_projections",
      "occupations_in_demand",
      "high_wage_high_demand_high_skill",
      "stem_occupations"
    ),
    category = c(
      "Industry Employment Projections",
      "Occupational Wage Information",
      "Oregon Agricultural Employment",
      "Occupational Employment Projections",
      "Occupations in Demand",
      "High-Wage High-Demand High-Skill Occupations",
      "STEM occupations"
    ),
    aliases = list(
      c("industry projections", "industry employment projections"),
      c("wage information", "occupational wage information", "occupation wage information"),
      c("agricultural employment", "oregon agricultural employment", "ag employment"),
      c("occupational projections", "occupational employment projections"),
      c("occupations in demand", "demand occupations"),
      c("high wage high demand high skill", "hwhdhs", "hwhd", "high demand high wage high skill"),
      c("stem", "stem occupations", "stem employment projections")
    )
  )
}

# These aliases keep the public interface tolerant of the geography labels
# used in different QualityInfo workbook releases.
oed_data_geography_aliases <- function() {
  tibble::tibble(
    geography = c(
      "Oregon",
      "Clackamas",
      "East Cascades",
      "Eastern Oregon",
      "Lane",
      "Mid-Valley",
      "Northwest Oregon",
      "Portland Tri-County",
      "Portland-Metro",
      "Rogue Valley",
      "Southwestern Oregon"
    ),
    aliases = list(
      c("Oregon", "Statewide"),
      c("Clackamas", "Clackamas County"),
      c("East Cascades"),
      c("Eastern Oregon"),
      c("Lane", "Lane County"),
      c("Mid-Valley", "Mid Valley"),
      c("Northwest Oregon", "Northwest"),
      c("Portland Tri-County", "Portland-Metro", "Portland Metro", "PMSA"),
      c("Portland-Metro", "Portland Metro", "Portland Tri-County", "PMSA"),
      c("Rogue Valley"),
      c("Southwestern Oregon", "Southwest Oregon")
    )
  )
}

# The /data catalog is based on workbook titles rather than stable file IDs.
# Keep the current titles here so callers can select files by human-readable
# category and geography names.
oed_data_projection_titles <- function() {
  tibble::tibble(
    geography = c(
      "Oregon",
      "East Cascades",
      "Eastern Oregon",
      "Lane",
      "Mid-Valley",
      "Northwest Oregon",
      "Portland Tri-County",
      "Rogue Valley",
      "Southwestern Oregon"
    ),
    industry_title = c(
      "Oregon Industry Employment Projections 2024-2034",
      "East Cascades Industry Employment Projections 2024-2034",
      "Eastern Oregon Industry Employment Projections, 2024-2034",
      "Lane Industry Employment Projections 2024-2034",
      "Mid-Valley Industry Employment Projections 2024-2034",
      "Northwest Oregon Industry Employment Projections 2024-2034",
      "Portland Tri-County Industry Projections 2024-2034",
      "Rogue Valley Industry Employment Projections 2024-2034",
      "Southwestern Oregon Industry Employment Projections 2024-2034"
    ),
    occupational_title = c(
      "Oregon Occupational Employment Projections 2024-2034",
      "East Cascades Occupational Employment Projections 2024-2034",
      "Eastern Oregon Occupational Employment Projections 2024-2034",
      "Lane Occupational Employment Projections 2024-2034",
      "Mid-Valley Occupational Employment Projections 2024-2034",
      "Northwest Oregon Occupational Employment Projections 2024-2034",
      "Portland Tri-County Occupational Projections 2024-2034",
      "Rogue Valley Occupational Employment Projections 2024-2034",
      "Southwestern Oregon Occupational Employment Projections 2024-2034"
    ),
    demand_title = c(
      "Oregon Occupations in Demand 2024-2034",
      "East Cascades Occupations in Demand 2024-2034",
      "Eastern Oregon Occupations in Demand 2024-2034",
      "Lane Occupations in Demand 2024-2034",
      "Mid-Valley Occupations in Demand 2024-2034",
      "Northwest Oregon Occupations in Demand 2024-2034",
      "Portland Tri-County Occupations in Demand 2024-2034",
      "Rogue Valley Occupations in Demand 2024-2034",
      "Southwestern Oregon Occupations in Demand 2024-2034"
    ),
    hwhdhs_title = c(
      "Oregon High-Wage, High-Demand, High-Skill Occupations 2024-2034",
      "East Cascades High-Wage, High-Demand, High-Skill Occupations 2024-2034",
      "Eastern Oregon High-Demand, High-Wage, High-Skill Occupations 2024-2034",
      "Lane High-Wage, High-Demand, High-Skill Occupations 2024-2034",
      "Mid-Valley High-Wage, High-Demand, High-Skill Occupations 2024-2034",
      "Northwest Oregon High-Wage, High-Demand, High-Skill Occupations 2024-2034",
      "Portland Tri-County High-Wage, High-Demand, High-Skill Occupations 2024-2034",
      "Rogue Valley High-Wage, High-Demand, High-Skill Occupations 2024-2034",
      "Southwestern Oregon High-Wage, High-Demand, High-Skill Occupations 2024-2034"
    ),
    stem_title = c(
      "Oregon STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "East Cascades STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "Eastern Oregon STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "Lane STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "Mid-Valley STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "Northwest STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "Portland Tri-County STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "Rogue Valley STEM Employment Projections and Wages by Detailed Occupation 2023-2033",
      "Southwestern Oregon STEM Employment Projections and Wages by Detailed Occupation 2023-2033"
    )
  )
}

oed_data_catalog <- function() {
  categories <- oed_data_category_lookup() |>
    dplyr::select(dplyr::all_of(c("category_key", "category")))

  projection_titles <- oed_data_projection_titles()
  wage_geographies <- c(
    "Oregon",
    "Clackamas",
    "East Cascades",
    "Eastern Oregon",
    "Lane",
    "Mid-Valley",
    "Northwest Oregon",
    "Portland-Metro",
    "Rogue Valley",
    "Southwestern Oregon"
  )
  wage_titles <- tibble::tibble(
    geography = wage_geographies,
    file_title = paste0(wage_geographies, " Occupational Wage Information")
  )

  bind_rows(
    projection_titles |>
      dplyr::transmute(
        category_key = "industry_projections",
        geography = .data$geography,
        file_title = .data$industry_title
      ),
    wage_titles |>
      dplyr::transmute(
        category_key = "occupational_wage_information",
        geography = .data$geography,
        file_title = .data$file_title
      ),
    tibble::tibble(
      category_key = "agricultural_employment",
      geography = "Oregon",
      file_title = "Oregon Agricultural Employment"
    ),
    projection_titles |>
      dplyr::transmute(
        category_key = "occupational_projections",
        geography = .data$geography,
        file_title = .data$occupational_title
      ),
    projection_titles |>
      dplyr::transmute(
        category_key = "occupations_in_demand",
        geography = .data$geography,
        file_title = .data$demand_title
      ),
    projection_titles |>
      dplyr::transmute(
        category_key = "high_wage_high_demand_high_skill",
        geography = .data$geography,
        file_title = .data$hwhdhs_title
      ),
    projection_titles |>
      dplyr::transmute(
        category_key = "stem_occupations",
        geography = .data$geography,
        file_title = .data$stem_title
      )
  ) |>
    dplyr::left_join(categories, by = "category_key") |>
    mutate(
      file_title_key = data_title_key(.data$file_title),
      file_title_family_key = data_title_family_key(.data$file_title),
      fallback_registry_version = "2026-08-07"
    ) |>
    dplyr::select(dplyr::all_of(c(
      "category_key", "category", "geography", "file_title", "file_title_key",
      "file_title_family_key", "fallback_registry_version"
    ))) |>
    arrange(.data$category, .data$geography)
}

data_resolve_categories <- function(Category) {
  if (is.null(Category)) {
    return(oed_data_category_lookup()$category_key)
  }

  lookup <- oed_data_category_lookup()

  resolved <- vapply(Category, function(value) {
    key <- data_title_key(value)
    hits <- lookup$category_key[vapply(seq_len(nrow(lookup)), function(i) {
      key %in% data_title_key(c(lookup$category_key[i], lookup$category[i], lookup$aliases[[i]]))
    }, logical(1))]

    if (length(hits) == 0) {
      stop(
        "No matching OED_Data category for: ", value,
        ". Use OED_Data(List = TRUE) to see available categories.",
        call. = FALSE
      )
    }

    hits[1]
  }, character(1))

  unique(resolved)
}

data_resolve_geographies <- function(Geographies) {
  if (is.null(Geographies)) {
    return(oed_data_geography_aliases()$geography)
  }

  lookup <- oed_data_geography_aliases()

  resolved <- lapply(Geographies, function(value) {
    key <- data_title_key(value)
    hits <- lookup$geography[vapply(seq_len(nrow(lookup)), function(i) {
      key %in% data_title_key(c(lookup$geography[i], lookup$aliases[[i]]))
    }, logical(1))]

    if (length(hits) == 0) {
      stop(
        "No matching OED_Data geography for: ", value,
        ". Use OED_Data(List = TRUE) to see available geographies.",
        call. = FALSE
      )
    }

    hits
  })

  unique(unlist(resolved, use.names = FALSE))
}

data_select_catalog <- function(catalog, Category = NULL, Geographies = NULL) {
  category_keys <- data_resolve_categories(Category)
  geography_keys <- data_resolve_geographies(Geographies)

  selected <- catalog |>
    filter(
      .data$category_key %in% category_keys,
      .data$geography %in% geography_keys
    )

  if (nrow(selected) == 0) {
    stop(
      "No OED_Data files match the requested Category and Geographies. ",
      "Use OED_Data(List = TRUE) to inspect available combinations.",
      call. = FALSE
    )
  }

  selected |>
    arrange(.data$category, .data$geography)
}

data_url_absolute <- function(href, base_url) {
  href <- stringr::str_squish(as.character(href))
  href <- data_html_decode(href)

  if (stringr::str_detect(href, "^https?://")) {
    url <- href
  } else if (stringr::str_starts(href, "//")) {
    url <- paste0("https:", href)
  } else {
    base_root <- stringr::str_match(
      base_url,
      "^(https?://[^/]+)"
    )[, 2]

    if (stringr::str_starts(href, "/")) {
      url <- paste0(base_root, href)
    } else {
      base_dir <- stringr::str_replace(
        base_url,
        "/[^/]*$",
        "/"
      )

      url <- paste0(base_dir, href)
    }
  }

  unname(gsub(" ", "%20", url, fixed = TRUE))
}

data_extract_links <- function(html, base_url) {
  matches <- stringr::str_match_all(
    html,
    stringr::regex("<a\\s+[^>]*href\\s*=\\s*['\"]([^'\"]+)['\"][^>]*>(.*?)</a>", ignore_case = TRUE, dotall = TRUE)
  )[[1]]

  if (nrow(matches) == 0) {
    return(tibble::tibble(download_url = character(), data_link_label = character()))
  }

  tibble::tibble(
    download_url = vapply(matches[, 2], data_url_absolute, character(1), base_url = base_url),
    data_link_label = matches[, 3] |>
      str_replace_all("<[^>]+>", " ") |>
      data_html_decode()
  ) |>
    filter(nzchar(.data$download_url)) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c("download_url", "data_link_label"))), .keep_all = TRUE)
}

data_match_catalog_links <- function(catalog, links) {
  link_keys <- bind_rows(
    links |>
      dplyr::transmute(
        file_title_key = data_title_key(.data$data_link_label),
        file_title_family_key = data_title_family_key(.data$data_link_label),
        download_url = .data$download_url,
        data_link_label = .data$data_link_label
      ),
    links |>
      mutate(
        url_file_name = .data$download_url |>
          stringr::str_remove("[?#].*$") |>
          basename() |>
          utils::URLdecode()
      ) |>
      dplyr::transmute(
        file_title_key = data_title_key(.data$url_file_name),
        file_title_family_key = data_title_family_key(.data$url_file_name),
        download_url = .data$download_url,
        data_link_label = .data$data_link_label
      )
  ) |>
    filter(nzchar(.data$file_title_key)) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("file_title_key")), .keep_all = TRUE)

  exact <- catalog |>
    dplyr::left_join(
      dplyr::select(link_keys, -dplyr::all_of("file_title_family_key")),
      by = "file_title_key"
    )
  family_links <- link_keys |>
    filter(nzchar(.data$file_title_family_key)) |>
    dplyr::group_by(.data$file_title_family_key) |>
    dplyr::filter(dplyr::n_distinct(.data$download_url) == 1L) |>
    dplyr::slice_head(n = 1L) |>
    dplyr::ungroup()
  family_index <- match(exact$file_title_family_key, family_links$file_title_family_key)
  use_family <- is.na(exact$download_url) & !is.na(family_index)
  exact$download_url[use_family] <- family_links$download_url[family_index[use_family]]
  exact$data_link_label[use_family] <- family_links$data_link_label[family_index[use_family]]
  exact$catalog_match <- ifelse(
    !is.na(exact$download_url),
    ifelse(use_family, "release-family", "exact-title"),
    "unmatched"
  )
  exact
}

data_page_catalog <- function(DataUrl = "https://www.qualityinfo.org/data") {
  html <- request(DataUrl) |>
    req_user_agent("Mozilla/5.0") |>
    oed_request_perform() |>
    httr2::resp_body_string()

  links <- data_extract_links(html, DataUrl)
  data_match_catalog_links(oed_data_catalog(), links)
}

# Sanitize source titles before using them as local filenames. This prevents
# URL or workbook labels from creating invalid paths on Windows.
