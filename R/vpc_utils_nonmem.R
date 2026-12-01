# R/vpc_utils_nonmem.R
# NONMEM-specific $DATA IGNORE= parsing utilities for the VPC tab.
# Standalone: no dependency on R/vpc_utils_common.R or the Monolix files.

#' Parse IGNORE statements from a NONMEM $DATA block
#'
#' Extract all `IGNORE=` directives from the `$DATA` block of a NONMEM
#' control stream. Inline comments (after `;`) are stripped and fully
#' commented lines are skipped before parsing. Comma-separated
#' `IGNORE=(cond1, cond2)` forms yield one condition per element.
#'
#' @param ctl_lines Character vector. Lines of the NONMEM control file.
#'
#' @return List with three elements: `conditions` (character vector of
#'   negated R filter expressions such as `"!(CMT > 2)"` applied row-wise
#'   after the data is parsed; wrapped in `dplyr::coalesce(..., FALSE)` for
#'   NA-safety), `ignore_chars` (character vector of leading-character
#'   comment markers to drop before parsing), and `ignore_nonnumeric`
#'   (logical; `TRUE` when `IGNORE=@` is present, meaning drop any row whose
#'   first non-blank character is not numeric/sign/decimal).
#'
#' @keywords internal
parse_nonmem_ignore <- function(ctl_lines) {
  nm_ops <- c("\\.EQ\\." = " == ", "\\.NE\\." = " != ",
               "\\.GE\\." = " >= ", "\\.LE\\." = " <= ",
               "\\.GT\\." = " > ",  "\\.LT\\." = " < ")

  # Strip inline comments; blank out fully commented lines
  ctl_lines <- sub(";.*$", "", ctl_lines)

  # Locate $DATA block
  data_start <- grep("^\\s*\\$DATA\\b", ctl_lines, ignore.case = TRUE)
  if (length(data_start) == 0)
    return(list(conditions = character(0), ignore_chars = character(0),
                ignore_nonnumeric = FALSE))

  # End at next $BLOCK
  block_starts <- grep("^\\s*\\$[A-Z]", ctl_lines, ignore.case = TRUE)
  next_block   <- block_starts[block_starts > data_start[1]][1]
  data_end     <- if (!is.na(next_block)) next_block - 1L else length(ctl_lines)

  data_lines <- ctl_lines[data_start[1]:data_end]

  conditions        <- character(0)
  ignore_chars      <- character(0)
  ignore_nonnumeric <- FALSE

  for (line in data_lines) {
    # ── Character-based IGNORE: IGNORE=@ or IGNORE=C (single char, not paren)
    char_m <- regmatches(line,
                         regexpr("(?i)IGNORE\\s*=\\s*([^(\\s])", line,
                                 perl = TRUE))
    if (length(char_m) > 0 && nchar(char_m) > 0) {
      ch <- sub("(?i)IGNORE\\s*=\\s*", "", char_m, perl = TRUE)
      if (ch == "@") {
        # @ is a wildcard: ignore any row not starting with a numeric character
        ignore_nonnumeric <- TRUE
      } else {
        ignore_chars <- unique(c(ignore_chars, ch))
      }
    }

    # ── Condition-based IGNORE: IGNORE=(cond1,cond2,...)
    cond_matches <- regmatches(
      line,
      gregexpr("(?i)IGNORE\\s*=\\s*\\([^)]+\\)", line, perl = TRUE)
    )[[1]]
    for (m in cond_matches) {
      inner <- sub("(?i)IGNORE\\s*=\\s*\\((.+)\\)", "\\1", m, perl = TRUE)
      for (cond in trimws(strsplit(inner, ",")[[1]])) {
        r_cond <- cond
        for (pat in names(nm_ops))
          r_cond <- gsub(pat, nm_ops[[pat]], r_cond, ignore.case = TRUE)
        conditions <- c(conditions, paste0("!dplyr::coalesce(", trimws(r_cond), ", FALSE)"))
      }
    }
  }

  list(conditions = conditions, ignore_chars = ignore_chars,
       ignore_nonnumeric = ignore_nonnumeric)
}


#' Apply NONMEM IGNORE character rules to a raw data body
#'
#' Drop `$DATA IGNORE=<char>` and `IGNORE=@` comment rows from a character
#' vector of raw (unparsed) data-file body lines. This is the
#' character-based half of [parse_nonmem_ignore()]'s output, applied before
#' the file is parsed into a data frame; the condition-based IGNORE=(cond)
#' rules are instead applied afterwards as dplyr filters on the parsed
#' frame.
#'
#' @param body Character vector of data-file lines with no header.
#' @param ignore_chars Character vector of leading-character comment markers
#'   whose rows should be dropped (from `IGNORE=<char>`, e.g. `IGNORE=C`).
#' @param ignore_nonnumeric Logical. When `TRUE`, drop any row whose first
#'   non-blank character is not numeric/sign/decimal (mirrors NONMEM's
#'   `$DATA IGNORE=@`).
#'
#' @return `body` with matching rows removed. Blank lines are always kept.
#'
#' @keywords internal
apply_nonmem_ignore_rules <- function(body, ignore_chars = character(0),
                                       ignore_nonnumeric = FALSE) {
  if (isTRUE(ignore_nonnumeric))
    body <- body[grepl("^\\s*[-+.0-9]", body) | nchar(trimws(body)) == 0]
  if (length(ignore_chars) > 0) {
    first_char <- substr(trimws(body, "left"), 1, 1)
    body <- body[!first_char %in% ignore_chars]
  }
  body
}


#' Extract the dataset file path from a NONMEM $DATA block
#'
#' Return the file token that immediately follows `$DATA`, resolved against
#' `ctl_dir` when the token is a relative path.
#'
#' @param ctl_lines Character vector. Lines of the NONMEM control file.
#' @param ctl_dir Character or `NULL`. Directory of the control file, used
#'   to resolve relative paths. `NULL` returns relative paths as-is.
#'
#' @return Character. Normalised (possibly non-existent) path string, or
#'   `NULL` when no `$DATA` block is present.
#'
#' @keywords internal
parse_nonmem_datafile <- function(ctl_lines, ctl_dir = NULL) {
  ctl_lines  <- sub(";.*$", "", ctl_lines)
  data_start <- grep("^\\s*\\$DATA\\b", ctl_lines, ignore.case = TRUE)
  if (length(data_start) == 0) return(NULL)

  data_line  <- ctl_lines[data_start[1]]
  file_token <- sub("(?i)^\\s*\\$DATA\\s+(\\S+).*$", "\\1", data_line, perl = TRUE)
  if (!nchar(file_token) || file_token == data_line) return(NULL)

  if (!is.null(ctl_dir) && !startsWith(file_token, "/"))
    file_token <- file.path(ctl_dir, file_token)

  normalizePath(file_token, mustWork = FALSE)
}


#' Read the NONMEM dataset named in a control stream
#'
#' Find the data file in the `$DATA` record of a NONMEM control stream, drop
#' the rows its `IGNORE=<char>` / `IGNORE=@` options exclude, strip a leading
#' `#` from the header and parse the file. This is the one place the app,
#' the downloaded VPC script and [verify_nonmem_translation()] read a NONMEM
#' dataset.
#'
#' The `IGNORE=(condition)` options are not applied here. They are returned
#' as R expressions in `conditions`, because [prep_vpc_dataset()] applies
#' them after numbering the rows by their position in the file.
#'
#' @param control_stream Character. Path to the NONMEM control stream
#'   (`.mod` / `.ctl`). A relative `$DATA` path is resolved against its
#'   folder.
#'
#' @return A list with `data` (a tibble; missing values `"."` read as `NA`),
#'   `conditions` (character vector of R filter expressions from
#'   `IGNORE=(...)`), and `data_path` (the resolved data file path).
#'
#' @examples
#' \dontrun{
#' nm   <- read_nonmem_data("run1.mod")
#' prep <- prep_vpc_dataset(nm$data, column_map = list(ID = "ID", TIME = "TIME", DV = "DV"),
#'                          mode = "nonmem",
#'                          opts = list(nonmem_ignore_conditions = nm$conditions))
#' }
#'
#' @export
read_nonmem_data <- function(control_stream) {
  if (!is.character(control_stream) || length(control_stream) != 1 ||
      !file.exists(control_stream))
    stop("Control stream not found: ", paste(control_stream, collapse = ", "))

  ctl_lines <- readLines(control_stream, warn = FALSE)
  data_path <- parse_nonmem_datafile(ctl_lines, ctl_dir = dirname(control_stream))
  if (is.null(data_path))
    stop("No $DATA record found in the control stream: ", control_stream)
  if (!file.exists(data_path))
    stop("Dataset not found: ", data_path)

  ig        <- parse_nonmem_ignore(ctl_lines)
  raw_lines <- readLines(data_path, warn = FALSE)
  header_idx <- which(nchar(trimws(raw_lines)) > 0)[1]
  if (is.na(header_idx))
    stop("Dataset is empty: ", data_path)

  header <- sub("^#", "", raw_lines[header_idx])
  body   <- raw_lines[-seq_len(header_idx)]
  body   <- apply_nonmem_ignore_rules(body, ig$ignore_chars, ig$ignore_nonnumeric)

  list(
    data = data.table::fread(text = paste(c(header, body), collapse = "\n"),
                             na.strings = ".") %>% dplyr::as_tibble(),
    conditions = ig$conditions,
    data_path  = data_path
  )
}
