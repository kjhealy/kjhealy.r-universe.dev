#!/usr/bin/env Rscript

# Add every public, non-fork, non-archived GitHub repo that is an R package
# (i.e. has a DESCRIPTION with a `Package` field at the repo root) to
# packages.json. Existing entries are left untouched.
#
# Usage:
#   Rscript --quiet sync-packages.R [--dry-run] [--include-forks]
#
# Repo names listed one per line in `exclude.txt` are skipped.
# Requires an authenticated `gh` CLI.

github_user <- "kjhealy"
packages_file <- "packages.json"
exclude_file <- "exclude.txt"

main <- function(args = commandArgs(trailingOnly = TRUE)) {
  dry_run <- "--dry-run" %in% args
  include_forks <- "--include-forks" %in% args

  existing <- jsonlite::read_json(packages_file)
  candidates <- fetch_r_package_repos(github_user) |>
    dplyr::filter(
      !is_archived,
      include_forks | !is_fork,
      !tolower(repo) %in% tolower(read_excludes(exclude_file)),
      !tolower(url) %in% tolower(purrr::map_chr(existing, "url")),
      !package %in% purrr::map_chr(existing, "package")
    ) |>
    dplyr::arrange(tolower(package))

  if (nrow(candidates) == 0) {
    cli::cli_alert_success("{.file {packages_file}} is up to date.")
    return(invisible())
  }

  cli::cli_alert_info("{nrow(candidates)} package{?s} to add:")
  cli::cli_ul(paste0(candidates$package, " (", candidates$url, ")"))

  if (dry_run) {
    cli::cli_alert_warning("Dry run: {.file {packages_file}} not modified.")
    return(invisible())
  }

  new_entries <- purrr::map2(
    candidates$package,
    candidates$url,
    \(package, url) list(package = package, url = url)
  )
  jsonlite::write_json(
    c(existing, new_entries),
    packages_file,
    pretty = 4,
    auto_unbox = TRUE
  )
  cli::cli_alert_success("Updated {.file {packages_file}}.")
}

fetch_r_package_repos <- function(user) {
  query <- '
    query($login: String!, $endCursor: String) {
      user(login: $login) {
        repositories(
          first: 100,
          after: $endCursor,
          privacy: PUBLIC,
          ownerAffiliations: OWNER
        ) {
          pageInfo { hasNextPage endCursor }
          nodes {
            name
            url
            isFork
            isArchived
            object(expression: "HEAD:DESCRIPTION") {
              ... on Blob { text }
            }
          }
        }
      }
    }'

  out <- system2(
    "gh",
    c(
      "api",
      "graphql",
      "--paginate",
      "-f",
      shQuote(paste0("query=", query)),
      "-f",
      shQuote(paste0("login=", user)),
      "--jq",
      shQuote(".data.user.repositories.nodes[]")
    ),
    stdout = TRUE
  )
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) {
    cli::cli_abort(c(
      "The GitHub API request failed.",
      "i" = "Check that {.code gh auth status} succeeds."
    ))
  }

  out |>
    purrr::map(\(line) jsonlite::fromJSON(line, simplifyVector = FALSE)) |>
    purrr::map(\(node) {
      tibble::tibble(
        repo = node$name,
        url = node$url,
        is_fork = node$isFork,
        is_archived = node$isArchived,
        package = description_package(node$object$text)
      )
    }) |>
    purrr::list_rbind() |>
    dplyr::filter(!is.na(package))
}

description_package <- function(text) {
  if (is.null(text)) {
    return(NA_character_)
  }
  dcf <- tryCatch(
    read.dcf(textConnection(text), fields = "Package"),
    error = \(e) matrix(NA_character_, 1, 1)
  )
  if (nrow(dcf) == 0) {
    return(NA_character_)
  }
  unname(dcf[1, 1])
}

read_excludes <- function(path) {
  if (!file.exists(path)) {
    return(character())
  }
  lines <- trimws(readLines(path, warn = FALSE))
  lines[nzchar(lines) & !startsWith(lines, "#")]
}

main()
