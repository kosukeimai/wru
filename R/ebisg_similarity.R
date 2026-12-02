#' How out of distribution are names for an eBISG model?
#'
#' The embedding models in eBISG predict race for names they have never seen,
#' and their predictions are less reliable, and overconfident, for names that
#' are far from the names they were trained on. This function measures that
#' distance for any set of names, before or after calling
#' \code{predict_race(..., model = "eBISG")}.
#'
#' Each name is embedded with the model's sentence transformer, in the same form
#' that \code{predict_race()} uses (Census-convention form for surnames and first
#' names; \code{"FIRST MIDDLE LAST"} for full names). Its similarity is the mean
#' cosine similarity of that embedding to the \code{k} nearest reference points,
#' the spherical k-means centres of the model's training names (the 2020 Census
#' surname or first-name tables, or, for the full-name model, the voter-file
#' names it was trained on; full-name centres that average fewer than 25
#' training names are not shipped). The percentile places the similarity among
#' held-out training names: a percentile of 5 means that only 5\% of names like
#' those the model was trained on are less familiar to it.
#'
#' For full names there are two references. \code{reference = "training"}
#' (the default) uses the centres of the voter-file names the full-name model
#' was trained on. \code{reference = "census"} uses only the public 2020 Census
#' tables: it computes the surname percentile and the first-name percentile and
#' reports the lower of the two, that is, the less familiar part of the name.
#' The Census version needs no full-name reference file and works with any
#' eBISG model that has surname and first-name references, but it separates
#' familiar from unfamiliar full names less sharply.
#'
#' @param names For \code{type = "surname"} or \code{"first"}, a character
#'   vector of names. For \code{type = "full"}, either a character vector of
#'   full names or a data frame with columns \code{first}, \code{middle}
#'   (optional), and \code{surname}, as passed to \code{predict_race()}.
#' @param type Which model the names are for: \code{"surname"}, \code{"first"},
#'   or \code{"full"}.
#' @param ebisg.model The eBISG model, as in \code{predict_race()}: a registry
#'   name or a custom list. A custom list supplies the reference files as
#'   \code{surname_ref}, \code{firstname_ref}, and \code{fullname_ref} (paths
#'   to \code{.npz} files).
#' @param reference For \code{type = "full"} only: \code{"training"} (centres
#'   of the full-name model's training names) or \code{"census"} (the less
#'   familiar of the surname and the first name, against the Census tables;
#'   \code{names} must then be a data frame with \code{first} and
#'   \code{surname}). Ignored for the other types.
#' @return A data frame with one row per input name: \code{name} (as given),
#'   \code{embedded} (the string that was embedded), \code{similarity}, and
#'   \code{percentile} (0 to 100). Missing or empty names get \code{NA}. With
#'   \code{reference = "census"}, \code{similarity} and \code{percentile} are
#'   those of the less familiar part, and the columns
#'   \code{surname_percentile} and \code{first_percentile} give both parts.
#' @examples
#' \dontrun{
#' ebisg_name_similarity(c("GARCIA", "NGUYEN", "XYZQWV"), type = "surname")
#' vf <- data.frame(first = "MARIA", middle = "JOSE", surname = "DOS SANTOS")
#' ebisg_name_similarity(vf, type = "full", ebisg.model = my_fullname_model)
#' ebisg_name_similarity(vf, type = "full", reference = "census")
#' }
#' @export
ebisg_name_similarity <- function(names, type = c("surname", "first", "full"),
                                  ebisg.model = "intfloat/multilingual-e5-large",
                                  reference = c("training", "census")) {
  type <- match.arg(type)
  reference <- match.arg(reference)
  if (type == "full" && reference == "census") {
    if (!is.data.frame(names) || !all(c("first", "surname") %in% names(names))) {
      stop("reference = 'census' needs a data frame with columns 'first' and 'surname'.")
    }
    mid <- if ("middle" %in% names(names)) names$middle else rep("", nrow(names))
    nz <- function(x) { x <- toupper(as.character(x)); x[is.na(x)] <- ""; x }
    key <- gsub("[[:space:]]+", " ", trimws(paste(nz(names$first), nz(mid), nz(names$surname))))
    s <- ebisg_name_similarity(names$surname, type = "surname", ebisg.model = ebisg.model)
    f <- ebisg_name_similarity(names$first, type = "first", ebisg.model = ebisg.model)
    ## the less familiar part; a name with one part missing is scored on the other
    use_f <- !is.na(f$percentile) & (is.na(s$percentile) | f$percentile < s$percentile)
    return(data.frame(name = key, embedded = key,
                      similarity = ifelse(use_f, f$similarity, s$similarity),
                      percentile = ifelse(use_f, f$percentile, s$percentile),
                      surname_percentile = s$percentile, first_percentile = f$percentile,
                      stringsAsFactors = FALSE))
  }
  cfg <- resolve_ebisg_model(ebisg.model)
  slot <- c(surname = "surname_ref", first = "firstname_ref", full = "fullname_ref")[[type]]
  ref <- cfg[[slot]]
  if (is.null(ref)) {
    stop("This eBISG model has no reference file for ", type, " names (", slot, ").",
         if (type == "full") " Use reference = 'census' for the version based on the Census tables.")
  }
  if (!is.null(cfg$tag)) ref <- file.path(ebisg_ref_preflight(cfg, ref), ref)
  if (!file.exists(ref)) stop("Reference file not found: ", ref)

  if (type == "full") {
    if (is.data.frame(names)) {
      if (!all(c("first", "surname") %in% names(names))) {
        stop("A data frame for type = 'full' needs columns 'first' and 'surname' (and optionally 'middle').")
      }
      mid <- if ("middle" %in% names(names)) names$middle else rep("", nrow(names))
      nz <- function(x) { x <- toupper(as.character(x)); x[is.na(x)] <- ""; x }
      ## the same key predict_race() builds for the full-name model
      key <- gsub("[[:space:]]+", " ", trimws(paste(nz(names$first), nz(mid), nz(names$surname))))
      shown <- key
    } else {
      shown <- as.character(names)
      key <- gsub("[[:space:]]+", " ", trimws(toupper(ifelse(is.na(shown), "", shown))))
    }
  } else {
    shown <- as.character(names)
    key <- embed_string(shown)  # Census-convention form, as in predict_race()
    key[is.na(key)] <- ""
  }

  out <- data.frame(name = shown, embedded = key, similarity = NA_real_,
                    percentile = NA_real_, stringsAsFactors = FALSE)
  ok <- !is.na(key) & key != ""
  if (any(ok)) {
    ensure_ebisg_python()
    u <- unique(key[ok])
    mod <- get_ebisg_module()
    res <- mod$name_similarity(as.list(u), ref_path = normalizePath(ref, winslash = "/"),
                               model_name = cfg$transformer, st_kwargs = cfg$st_kwargs)
    sim <- as.numeric(res[[1]]); pct <- as.numeric(res[[2]])
    i <- match(key[ok], u)
    out$similarity[ok] <- sim[i]
    out$percentile[ok] <- pct[i]
  }
  out
}


## Download a registry model's reference file (as ebisg_data_preflight does for
## the MLP weights) and return its directory.
ebisg_ref_preflight <- function(cfg, file) {
  dest <- ifelse(getOption("wru_data_wd", default = FALSE), getwd(), tempdir())
  if (!file.exists(file.path(dest, file))) {
    tryCatch(
      piggyback::pb_download(file = file, repo = "kosukeimai/wru", dest = dest,
                             .token = "", tag = cfg$tag),
      error = function(e) stop("Failed to download the eBISG reference file: ", e$message)
    )
  }
  dest
}
