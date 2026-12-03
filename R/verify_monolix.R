#' Verify a translated Monolix model against Monolix PRED/IPRED output
#'
#' Simulate a translated mrgsolve model against the dataset of a Monolix
#' project, using the population and individual (mode) estimates the project
#' wrote to its result folder, and compare the result with Monolix's own
#' `popPred` and `indivPred_mode` in `predictions.txt` (or one
#' `predictions_<obs>.txt` per observation model). The dataset is prepared
#' with [prep_vpc_dataset()], so Verification and the VPC use the same rows.
#' Rows are paired with the predictions file by their position in the raw
#' data file (`ROW`), because Monolix writes the predictions in that order.
#'
#' The project must have been run, so its result folder (the folder next to
#' the `.mlxtran` file with the same name) holds
#' `IndividualParameters/estimatedRandomEffects.txt` and the predictions
#' file(s). A MonolixSuite installation and the `lixoftConnectors` package
#' are required.
#'
#' @param model Character. The translated model source (one string or a
#'   character vector of lines) or a path to an existing mrgsolve `.cpp`
#'   file.
#' @param project_path Character. Path to the `.mlxtran` project file.
#' @param monolix_path Character. Path to the MonolixSuite installation
#'   directory, e.g. `"/path/to/MonolixSuite2024R1"`.
#' @param components List or `NULL`. The `components` element returned by
#'   [monolix2mrgsolve()] for this project (the Shiny app passes the one it
#'   already holds). It supplies the IOV information and the DVID map. When
#'   `NULL`, [monolix2mrgsolve()] is called to obtain it.
#'
#' @return A list with `plot` (one row of PRED and IPRED panels per
#'   observation model, stacked), `message` (the outcome and the dataset
#'   filters detected in the project) and `data` (a named list with one data
#'   frame per observation model: the Monolix predictions plus `MRGPRED` and
#'   `MRGIPRED`). An error is raised if the result folder, the ETA file or
#'   the predictions file cannot be found, or if the number of rows does not
#'   match.
#'
#' @examples
#' \dontrun{
#' proj <- "run14.mlxtran"
#' mlx  <- "/path/to/MonolixSuite2024R1"
#' tr   <- monolix2mrgsolve(proj, mlx)
#' ver  <- verify_monolix_translation(tr$code, proj, mlx,
#'                                    components = tr$components)
#' ver$plot
#' }
#'
#' @importMethodsFrom mrgsolve labels
#' @export
verify_monolix_translation <- function(model, project_path, monolix_path,
                                       components = NULL) {

  code <- if (length(model) == 1 && file.exists(model)) {
    paste(readLines(model, warn = FALSE), collapse = "\n")
  } else {
    paste(model, collapse = "\n")
  }
  if (!nzchar(trimws(code)))
    stop("No translated model found. Translate the project first.")
  mod <- mrgsolve::mcode("mlx_verify_mod", code, quiet = TRUE)

  if (is.null(components))
    components <- monolix2mrgsolve(project_path, monolix_path)$components

  # Locate result folder: same dir as .mlxtran, same name (no extension)
  proj_name  <- tools::file_path_sans_ext(basename(project_path))
  result_dir <- file.path(dirname(project_path), proj_name)
  if (!dir.exists(result_dir))
    stop("Result folder not found: ", result_dir)

  # Same dataset prep as the VPC. prep_vpc_dataset() numbers rows by their
  # position in the raw file (ROW) before filtering/sorting, which is the
  # order Monolix writes predictions.txt in. ROW is therefore the rejoin key
  # for EVID/DVID/DV_OBS and the key for pairing each mrgsolve row with its
  # predictions.txt row.
  mlx_opts  <- monolix_dataset_opts(project_path, monolix_path)
  data_info <- mlx_opts$data_info
  raw_dat   <- data.table::fread(data_info$dataFile, na.strings = ".") %>%
    dplyr::as_tibble() %>%
    dplyr::mutate(ROW = dplyr::row_number())
  dat <- prep_vpc_dataset(raw_dat, list(), mode = "monolix", opts = mlx_opts)$data

  # Monolix labels individual-result files (estimatedRandomEffects.txt, etc.)
  # using the [CONTENT] "identifier" column when the project declares one
  # (e.g. USUBJID), else the "id" column. Map those labels to dat$ID (the
  # encoded id the simulation joins on) through ROW.
  id_col_raw         <- data_info$header[data_info$headerTypes == "id"]
  if (length(id_col_raw) != 1) id_col_raw <- "ID"
  identifier_col_raw <- data_info$header[data_info$headerTypes == "identifier"]
  if (length(identifier_col_raw) != 1) identifier_col_raw <- id_col_raw

  # Occasion column (for IOV designs) -- estimatedRandomEffects.txt keeps the
  # dataset's raw occasion column name (e.g. "dose_cumsum"); dat keeps that
  # SAME name unchanged, because it doubles as the mrgsolve $PARAM
  # occasion-indicator regressor that the translated model's $MAIN cascade
  # reads directly.
  occ_col_raw <- data_info$header[data_info$headerTypes == "occ"]
  if (length(occ_col_raw) != 1) occ_col_raw <- NA_character_

  # Load ETAs from IndividualParameters/estimatedRandomEffects.txt
  eta_file <- file.path(result_dir, "IndividualParameters",
                        "estimatedRandomEffects.txt")
  if (!file.exists(eta_file))
    stop("ETA file not found: ", eta_file)
  eta_df <- utils::read.table(eta_file, header = TRUE, sep = ",",
                              check.names = FALSE)

  eta_cols  <- grep("^eta_.*_mode$", names(eta_df), value = TRUE)
  eta_param <- sub("^eta_(.*)_mode$", "\\1", eta_cols)
  is_iov    <- eta_param %in% components$iov_param_names

  # Align eta_df$id with dat$ID through the raw-file row of each record.
  id_key_vals <- raw_dat[[identifier_col_raw]][match(dat$ROW, raw_dat$ROW)]
  id_lookup   <- stats::setNames(dat$ID, as.character(id_key_vals))
  id_lookup   <- id_lookup[!duplicated(names(id_lookup))]
  eta_df      <- eta_df %>%
    dplyr::mutate(id = unname(id_lookup[as.character(.data$id)]))

  # Build one wide row per subject with every $OMEGA slot the translated
  # model declares:
  #  - pure-BSV parameters: a single omega_<param> value per id.
  #  - IOV parameters: estimatedRandomEffects.txt reports a single
  #    eta_<param>_mode value per (id, occasion) that is already the FULL
  #    combined BSV+IOV realization at that occasion (verified: it varies
  #    by occasion for the same subject) -- Monolix does not decompose it
  #    back into separate id-level and occasion-level components. For
  #    genuine Monte-Carlo simulation the translated model has N
  #    independent omega_<param>_iov_<occ> slots (see $OMEGA/$MAIN
  #    generation), so we pivot wider and route each subject's per-occasion
  #    combined value into the matching slot; occasions that subject never
  #    had default to 0 (harmless -- the $MAIN cascade never selects an
  #    occasion the current record doesn't have). The id-level BSV slot
  #    omega_<param> is pinned to 0 so the combined per-occasion value
  #    alone reproduces Monolix's exact estimate.
  wide_df <- eta_df %>% dplyr::select(dplyr::all_of("id")) %>% dplyr::distinct()

  bsv_param <- unique(eta_param[!is_iov])
  if (length(bsv_param) > 0) {
    bsv_cols  <- paste0("eta_", bsv_param, "_mode")
    bsv_names <- paste0("omega_", bsv_param)
    bsv_df <- eta_df %>%
      dplyr::select(dplyr::all_of(c("id", bsv_cols))) %>%
      dplyr::distinct(.data$id, .keep_all = TRUE)
    names(bsv_df) <- c("id", bsv_names)
    wide_df <- wide_df %>% dplyr::left_join(bsv_df, by = "id")
  }

  iov_param_names_here <- unique(eta_param[is_iov])
  if (length(iov_param_names_here) > 0 && !is.na(occ_col_raw) &&
      occ_col_raw %in% names(eta_df)) {
    for (p in iov_param_names_here) {
      lvl      <- components$iov_param_to_level[[p]]
      occ_vals <- components$iov_occasion_values[[lvl]]
      val_col  <- paste0("eta_", p, "_mode")

      slot_df <- eta_df %>%
        dplyr::select(dplyr::all_of(c("id", occ_col_raw, val_col))) %>%
        stats::setNames(c("id", "occ", "value")) %>%
        dplyr::distinct(.data$id, .data$occ, .keep_all = TRUE) %>%
        dplyr::mutate(slot = paste0("omega_", p, "_iov_", .data$occ)) %>%
        dplyr::select(dplyr::all_of(c("id", "slot", "value"))) %>%
        tidyr::pivot_wider(names_from = "slot", values_from = "value",
                           values_fill = 0)

      # Ensure every occasion slot the $OMEGA block declares exists, even
      # if no subject in this dataset happened to have that occasion.
      missing_slots <- setdiff(paste0("omega_", p, "_iov_", occ_vals), names(slot_df))
      for (m in missing_slots) slot_df[[m]] <- 0

      wide_df <- wide_df %>% dplyr::left_join(slot_df, by = "id")
      wide_df[[paste0("omega_", p)]] <- 0
    }
  }

  # etasrc = "data" requires ETA1, ETA2, ... matching $OMEGA diagonal order.
  # Use labels(omat()) -- names(omat()) returns one entry per block, not per
  # parameter, and gives wrong positions for annotated/correlated OMEGA blocks.
  omega_order <- unlist(labels(mrgsolve::omat(mod)))
  for (i in seq_along(omega_order)) {
    nm <- omega_order[i]
    if (nm %in% names(wide_df))
      wide_df[[paste0("ETA", i)]] <- wide_df[[nm]]
  }

  dat <- dplyr::left_join(dat, wide_df, by = c("ID" = "id"))

  # Drop rows for subjects Monolix filtered out -- they have no ETAs and
  # would inflate the mrgsolve output beyond the predictions file row count.
  if ("ETA1" %in% names(dat))
    dat <- dat %>% dplyr::filter(!is.na(.data$ETA1))

  pred_file_single <- file.path(result_dir, "predictions.txt")
  dvid_map_i       <- components$dvid_map

  if (!is.null(dvid_map_i) && nrow(dvid_map_i) > 0) {

    # Monolix's file-naming depends on how many observation models are
    # actually FITTED (dvid_map, from getContinuousObservationModel()),
    # not on how many DVID values exist in the raw dataset. A dataset can
    # carry multiple DVIDs while only one is fitted (e.g. DVID=1 unused,
    # only DVID=2/y2 modeled) -- Monolix then writes the un-suffixed
    # "predictions.txt", never "predictions_y2.txt", so skip straight to
    # the single-file name rather than probing for one that can't exist.
    if (nrow(dvid_map_i) == 1) {
      expected_files <- pred_file_single
      found          <- file.exists(pred_file_single)
    } else {
      # Predictions files are always named "predictions_<obs_variable>.txt"
      # using Monolix's ORIGINAL observation variable name (verified against
      # Monolix output) -- construct the expected path directly per dvid_map
      # row instead of listing files and reverse-matching a "y"/"y_"-stripped
      # identifier. That approach silently dropped observations whose
      # obs_variable doesn't round-trip through the strip (e.g.
      # "y_BRAIN_PK_CD" -> "BRAIN_PK_CD" but the filename keeps the
      # underscore), and then shifted DVID indices for every remaining
      # observation since they were recomputed via seq_along() over the
      # shrunken file list rather than read from mrgsolve_dvid.
      # Use monolix_obs_variable, not obs_variable -- for purely-numeric
      # names (y3, y6) obs_variable gets renamed to y3_/y6_ elsewhere for
      # the mrgsolve translation, but Monolix's own output files keep the
      # original, un-renamed name.
      file_obs_var   <- if ("monolix_obs_variable" %in% names(dvid_map_i))
        dvid_map_i$monolix_obs_variable else dvid_map_i$obs_variable
      expected_files <- file.path(result_dir,
                                  paste0("predictions_", file_obs_var, ".txt"))
      found          <- file.exists(expected_files)
    }

    if (!any(found))
      stop("No predictions file found in: ", result_dir,
           "\nExpected one of: ", paste(basename(expected_files), collapse = ", "),
           "\nActual files present: ",
           paste(list.files(result_dir, pattern = "^predictions"), collapse = ", "))

    pred_files    <- expected_files[found]
    dvid_map_used <- dvid_map_i[found, ]
    dvid_labels   <- paste0("y", dvid_map_used$dvid_identifier)
    dvid_filter   <- dvid_map_used$mrgsolve_dvid
  } else {
    # Single-observation project (no dvid_map) -- fall back to listing.
    pred_files_all <- sort(list.files(result_dir,
                                      pattern = "^predictions_y.+\\.txt$",
                                      full.names = TRUE))
    if (length(pred_files_all) > 0) {
      file_dvid_ids <- sub("^predictions_y(.+)\\.txt$", "\\1", basename(pred_files_all))
      pred_files    <- pred_files_all
      dvid_labels   <- paste0("y", file_dvid_ids)
    } else if (file.exists(pred_file_single)) {
      pred_files  <- pred_file_single
      dvid_labels <- "y"
    } else {
      stop("No predictions file found in: ", result_dir,
           "\nActual files present: ",
           paste(list.files(result_dir, pattern = "^predictions"), collapse = ", "))
    }

    # Parse raw Monolix DVID values from filename labels (e.g. "y3" -> 3).
    # Returns NA for alphanumeric names, falling back to sequential index.
    dvid_numeric <- suppressWarnings(as.integer(sub("^y", "", dvid_labels)))
    dvid_filter  <- ifelse(!is.na(dvid_numeric), dvid_numeric, seq_along(dvid_labels))
  }

  # Adjust RATE for F_CMT: mrgsolve duration = F_CMT * AMT / RATE,
  # but Monolix uses AMT / RATE. Multiplying RATE by F_CMT on dose rows
  # cancels the F_CMT and aligns the infusion duration.
  # PRED and IPRED need separate datasets: F depends on omega (individual
  # ETAs), so population vs individual simulations have different F values.
  cmt_names   <- mod@cmtL
  f_var_names <- paste0("F_", cmt_names)
  defined_f   <- f_var_names[vapply(f_var_names, function(v)
    grepl(paste0("\\b", v, "\\s*="), code), logical(1))]
  has_inf     <- "RATE" %in% names(dat) && any(
    dat$EVID == 1 & !is.na(dat$RATE) & dat$RATE > 0, na.rm = TRUE
  )

  if (length(defined_f) > 0 && has_inf) {
    new_f <- setdiff(defined_f, mod@capture)
    mod_f <- mrgsolve::mcode(
      "_f_extract",
      paste0(code, "\n$CAPTURE ", paste(new_f, collapse = " ")),
      quiet = TRUE
    )

    extract_f_at_doses <- function(pre_fn, mrgsim_args = list()) {
      d_tmp <- dat %>% dplyr::mutate(.ROW_F = dplyr::row_number())
      sim   <- pre_fn(mod_f) %>% mrgsolve::data_set(d_tmp) %>%
        mrgsolve::carry_out(.ROW_F)
      out   <- do.call(mrgsolve::mrgsim_df, c(list(sim), mrgsim_args))
      out %>%
        dplyr::inner_join(
          d_tmp %>% dplyr::filter(.data$EVID == 1) %>%
            dplyr::select(dplyr::all_of(".ROW_F")),
          by = ".ROW_F"
        ) %>%
        dplyr::select(dplyr::all_of(c(".ROW_F", new_f)))
    }

    apply_f_to_rate <- function(d, f_vals) {
      d_adj <- d %>%
        dplyr::mutate(.ROW_F = dplyr::row_number()) %>%
        dplyr::left_join(f_vals, by = ".ROW_F")
      for (fv in new_f) {
        cmt_name <- sub("^F_", "", fv)
        mask <- d_adj$EVID == 1 & !is.na(d_adj$RATE) &
          d_adj$RATE > 0 & !is.na(d_adj[[fv]]) &
          d_adj$CMT == cmt_name
        d_adj$RATE[mask] <- d_adj$RATE[mask] * d_adj[[fv]][mask]
      }
      d_adj %>% dplyr::select(-dplyr::all_of(c(".ROW_F", new_f)))
    }

    f_pred    <- extract_f_at_doses(function(m) m %>% mrgsolve::zero_re())
    dat_pred  <- apply_f_to_rate(dat, f_pred)

    f_ipred   <- extract_f_at_doses(
      function(m) m %>% mrgsolve::zero_re(sigma),
      mrgsim_args = list(etasrc = "data")
    )
    dat_ipred <- apply_f_to_rate(dat, f_ipred)
  } else {
    dat_pred  <- dat
    dat_ipred <- dat
  }

  # ROW was set on the raw file before any filter/sort and survives untouched
  # through prep_vpc_dataset()/apply_f_to_rate() -- neither drops unrecognized
  # columns or duplicates rows -- so it is already the raw-file-order key on
  # dat_pred/dat_ipred here. Do NOT reassign it via row_number() at this
  # point: that would renumber by the ID/TIME-sorted order mrgsolve simulates
  # on, losing the original file order predictions.txt follows.

  # Helper: filter sim output to the rows Monolix predictions cover. The
  # dataset prep has already dropped MDV == 1 rows, which Monolix ignores.
  # After remapping, mrgsolve DVID i = i (sequential).
  filter_obs_rows <- function(sim_df, mrg_dvid) {
    rows <- sim_df %>% dplyr::filter(.data$EVID == 0)
    if (!is.na(mrg_dvid)) rows <- rows %>% dplyr::filter(.data$DVID == mrg_dvid)
    rows %>% dplyr::filter(!is.na(.data$DV_OBS))
  }

  # PRED simulation (zero_re -- all ETAs = 0). Carry ROW so rows can be paired
  # with predictions.txt by matching order below, and used to rejoin
  # EVID/DVID/DV_OBS after mrgsim.
  pred_sim_full <- mod %>% mrgsolve::zero_re() %>%
    mrgsolve::data_set(dat_pred) %>% mrgsolve::carry_out(ROW) %>%
    mrgsolve::mrgsim_df() %>%
    dplyr::left_join(
      dat_pred %>% dplyr::select(dplyr::all_of(c("ROW", "EVID", "DVID", "DV"))) %>%
        dplyr::rename(DV_OBS = "DV"),
      by = "ROW")

  # IPRED simulation (zero sigma, ETAs from data columns)
  ipred_sim_full <- mod %>% mrgsolve::zero_re(sigma) %>%
    mrgsolve::data_set(dat_ipred) %>% mrgsolve::carry_out(ROW) %>%
    mrgsolve::mrgsim_df(etasrc = "data") %>%
    dplyr::left_join(
      dat_ipred %>% dplyr::select(dplyr::all_of(c("ROW", "EVID", "DVID", "DV"))) %>%
        dplyr::rename(DV_OBS = "DV"),
      by = "ROW")

  # Build one row of plots per DVID
  per_dvid <- lapply(seq_along(pred_files), function(i) {
    # read.table() preserves the file's row order, which is a Monolix export
    # -- Monolix writes predictions.txt in the same relative order as the raw
    # dataset it read (verified empirically), just dropping excluded rows.
    # Sorting the mrgsolve side by ROW recovers that same raw order, so the
    # two line up row-for-row without relying on ID re-encoding or TIME value
    # matching (dat$ID is re-encoded via as.numeric(as.factor(ID)), which
    # need not match Monolix's own subject ordering; TIME equality risks
    # floating-point precision mismatches).
    pred_tbl <- utils::read.table(pred_files[[i]], header = TRUE,
                                  sep = ",", check.names = FALSE) %>%
      dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric))

    # Always use "Y" -- the model routes the correct endpoint per DVID via
    # if(DVID==N) in $TABLE. Filter by sequential mrgsolve DVID (i).
    pred_vals  <- filter_obs_rows(pred_sim_full,  dvid_filter[i]) %>%
      dplyr::arrange(.data$ROW) %>% dplyr::pull("Y")
    ipred_vals <- filter_obs_rows(ipred_sim_full, dvid_filter[i]) %>%
      dplyr::arrange(.data$ROW) %>% dplyr::pull("Y")

    if (nrow(pred_tbl) != length(pred_vals))
      stop(sprintf(
        "Row mismatch for %s: predictions file has %d rows, mrgsolve PRED has %d",
        dvid_labels[i], nrow(pred_tbl), length(pred_vals)))

    combined <- dplyr::bind_cols(
      pred_tbl,
      MRGPRED  = pred_vals,
      MRGIPRED = ipred_vals
    )

    p1 <- ggplot2::ggplot(combined, ggplot2::aes(x = .data$popPred, y = .data$MRGPRED)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
      ggplot2::geom_point(alpha = 0.5) + ggplot2::theme_bw() + ggplot2::coord_equal() +
      ggplot2::labs(title = paste0("PRED [", dvid_labels[i], "]"),
                    x = "Monolix popPred", y = "mrgsolve PRED")

    p2 <- ggplot2::ggplot(combined, ggplot2::aes(x = .data$indivPred_mode, y = .data$MRGIPRED)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
      ggplot2::geom_point(alpha = 0.5) + ggplot2::theme_bw() + ggplot2::coord_equal() +
      ggplot2::labs(title = paste0("IPRED [", dvid_labels[i], "]"),
                    x = "Monolix indivPred_mode", y = "mrgsolve IPRED")

    list(plot = patchwork::wrap_plots(p1, p2, ncol = 2), data = combined)
  })

  filt <- parse_mlx_dataset_filters(project_path, id_col = id_col_raw)
  filter_text <- if (length(filt$description) == 0) {
    "Filters (auto): none detected"
  } else {
    paste0("Filters (auto): ", paste(filt$description, collapse = "; "))
  }

  list(
    plot    = patchwork::wrap_plots(lapply(per_dvid, `[[`, "plot"), ncol = 1),
    message = paste0("Verification complete\n", filter_text),
    data    = stats::setNames(lapply(per_dvid, `[[`, "data"), dvid_labels)
  )
}
