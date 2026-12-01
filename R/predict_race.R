#' Race prediction function.
#'
#' \code{predict_race} makes probabilistic estimates of individual-level race/ethnicity.
#'
#' This function implements the Bayesian race prediction methods outlined in
#' Imai and Khanna (2015). The function produces probabilistic estimates of
#' individual-level race/ethnicity, based on surname and geolocation.
#' @param voter.file An object of class \code{data.frame}.
#' Must contain a row for each individual being predicted,
#' as well as a field named \code{\var{surname}} containing each individual's surname.
#' If using geolocation in predictions, \code{\var{voter.file}} must contain a field named
#' \code{\var{state}}, which contains the two-character abbreviation for each individual's
#' state of residence (e.g., \code{"nj"} for New Jersey).
#' If using Census geographic data in race/ethnicity predictions,
#' \code{\var{voter.file}} must also contain at least one of the following fields:
#' \code{\var{county}}, \code{\var{tract}}, \code{\var{block_group}}, \code{\var{block}}, 
#' and/or \code{\var{place}}.
#' These fields should contain character strings matching U.S. Census categories.
#' County is three characters (e.g., \code{"031"} not \code{"31"}),
#' tract is six characters, block group is usually a single character and block
#'  is four characters. Place is five characters.
#' See below for other optional fields.
#' @param census.surname Deprecated in favor of \code{name_source}. If supplied,
#'  \code{TRUE} maps to \code{name_source = "mixed"} and \code{FALSE} to
#'  \code{name_source = "vf_only"}, with a warning. Default \code{NULL}.
#' @param name_source One of \code{"mixed"} (default; union of the Census and
#'  voter-file dictionaries, Census winning on overlapping names), \code{"census_only"}
#'  (Census dictionaries only; errors if middle names are requested), or
#'  \code{"vf_only"} (augmented voter-file dictionaries only).
#' @param surname.only A \code{TRUE}/\code{FALSE} object. If \code{TRUE}, race predictions will
#'  only use surname data and calculate Pr(Race | Surname). Default is \code{FALSE}.
#' @param census.geo An optional character vector specifying what level of
#' geography to use to merge in U.S. Census geographic data. Currently
#' \code{"county"}, \code{"tract"}, \code{"block_group"}, \code{"block"}, and \code{"place"} 
#' are supported.
#' Note: sufficient information must be in user-defined \code{\var{voter.file}} object.
#' If \code{\var{census.geo} = "county"}, then \code{\var{voter.file}}
#' must have column named \code{county}.
#' If \code{\var{census.geo} = "tract"}, then \code{\var{voter.file}}
#' must have columns named \code{county} and \code{tract}.
#' And if \code{\var{census.geo} = "block"}, then \code{\var{voter.file}}
#' must have columns named \code{county}, \code{tract}, and \code{block}.
#' If \code{\var{census.geo} = "place"}, then \code{\var{voter.file}}
#' must have column named \code{place}.
#' If `census.geo = "zcta"`, then `voter.file` must have column named `zcta`.
#' Specifying \code{\var{census.geo}} will call \code{census_helper} function
#' to merge Census geographic data at specified level of geography.
#' 
#' @param census.key A character object specifying user's Census API key.
#'   Required if `census.geo` is specified, because a valid Census API key is
#'   required to download Census geographic data.
#'   
#'   If [`NULL`], the default, attempts to find a census key stored in an
#'   [environment variable][Sys.getenv] named `CENSUS_API_KEY`.
#'   
#' @param census.data A list indexed by two-letter state abbreviations,
#' which contains pre-saved Census geographic data.
#' Can be generated using \code{get_census_data} function.
#' @param age An optional \code{TRUE}/\code{FALSE} object specifying whether to
#' condition race predictions on age (in addition to surname and geolocation).
#' Default is \code{FALSE}. Must be same as \code{\var{age}} in \code{\var{census.data}} object.
#' May only be set to \code{TRUE} if \code{census.geo} option is specified.
#' If \code{TRUE}, \code{\var{voter.file}} should include a numerical variable \code{\var{age}}.
#' Not supported when \code{model = "fBISG"}, which does not condition on age.
#' @param sex optional \code{TRUE}/\code{FALSE} object specifying whether to
#' condition race predictions on sex (in addition to surname and geolocation).
#' Default is \code{FALSE}. Must be same as \code{\var{sex}} in \code{\var{census.data}} object.
#' May only be set to \code{TRUE} if \code{census.geo} option is specified.
#' If \code{TRUE}, \code{\var{voter.file}} should include a numerical variable \code{\var{sex}},
#' where \code{\var{sex}} is coded as 0 for males and 1 for females.
#' Not supported when \code{model = "fBISG"}, which does not condition on sex.
#' @param year An optional character vector specifying the year of U.S. Census geographic
#' data to be downloaded. Use \code{"2010"}, or \code{"2020"}. Default is \code{"2020"}.
#' @param party Deprecated and currently has no effect. Party registration was
#' used to condition the priors by the pre-2.0 implementation
#' (\code{.predict_race_old}), which the "BISG", "fBISG" and "eBISG" models
#' replaced; none of them accept it. Supplying it now raises a warning and the
#' predictions are unchanged.
#' @param retry The number of retries at the census website if network interruption occurs.
#' @param return.unmatched Logical, defaults to FALSE. If TRUE, appends boolean
#'  columns reporting whether each name was found in the name dictionary:
#'  \code{last_matched}, plus \code{first_matched} and \code{middle_matched}
#'  when those names are used. The flags use the same dictionary match for every
#'  \code{model}, so results are comparable across models and name selections.
#'  They are computed before imputation, so a row whose probabilities were only
#'  imputed (or, for \code{model = "eBISG"}, supplied by the embedding model)
#'  still reads as unmatched.
#' @param impute.missing Logical, defaults to TRUE. Should missing be imputed?
#' @param unmatched.fill Character, how a name that is not in the name
#'  dictionary enters the formula when \code{impute.missing = TRUE}.
#'  \code{"mean"} (default) uses the column mean of Pr(name | race) over the
#'  names in \var{voter.file}, as in earlier versions of wru. \code{"uniform"}
#'  uses the same Pr(name | race) for every race, so an unmatched name carries
#'  no information and the prediction rests on the geography (and any matched
#'  name components). Applies to \code{model = "BISG"}, \code{"fBISG"} and
#'  \code{"eBISG"}; under eBISG, unmatched surnames and first names are
#'  predicted by the embedding model, so the fill only reaches name components
#'  without one (e.g., middle names). Can also be set with
#'  \code{options(wru.unmatched_fill = "uniform")}.
#' @param skip_bad_geos Logical. Option to have the function skip any geolocations that are not present 
#' in the census data, returning a partial data set. Default is set to \code{FALSE}, in which case it
#' will break and provide error message with a list of offending geolocations.
#' @param use.counties A logical, defaulting to FALSE. Should census data be filtered by counties 
#' available in \var{census.data}?
#' @param model Character string: "BISG" (default), "fBISG" (fully-Bayesian with
#' error correction), "eBISG" (embedding-supplemented BISG, which uses
#' text embeddings to predict race probabilities for names not found
#' in Census surname lists), or "lBISG" (list-powered BISG, which uses a name
#' list for each group instead of a name-by-race table). The eBISG and lBISG
#' models require Python with sentence-transformers and torch (and, for lBISG,
#' scikit-learn and scipy). Run
#' \code{\link{setup_ebisg}} or \code{\link{setup_lbisg}} to install them.
#' @param lists Required when \code{model = "lBISG"}. A named list with any of
#' \code{"whi"}, \code{"bla"}, \code{"his"}, \code{"asi"} and \code{"oth"},
#' each a vector of names typical of that group. To divide a group into
#' subgroups, give a named list of vectors instead, for example
#' \code{asi = list(chinese = ..., japanese = ..., other_asian = ...)}, and set
#' \code{control = lbisg_control(exhaustive = TRUE)}. The output then contains
#' a \code{pred.<subgroup>} column for each subgroup. Any of \code{"whi"},
#' \code{"bla"}, \code{"his"} and \code{"asi"} without a list is assigned a
#' list constructed from the Census name table, and \code{"oth"} without a list
#' is the residual group. To use first names as well, pass
#' \code{list(surname = <lists>, first = <lists>)}. See \code{\link{lbisg}}
#' for groups outside the Census categories.
#' @param ebisg.model Character string (HuggingFace model ID) or named list
#' specifying which embedding model to use when \code{model = "eBISG"}.
#' The only built-in option is \code{"intfloat/multilingual-e5-large"}
#' (default; 1024-dim), which is keyed by its full HuggingFace ID for
#' consistency with the Python side. To use a different sentence-transformer,
#' pass a named list with elements \code{transformer} (HuggingFace model ID),
#' \code{dim} (embedding dimension), and \code{surname_mlp},
#' \code{firstname_mlp} (paths to custom .pt checkpoints).
#' @param name.dictionaries Optional named list of \code{data.frame}'s 
#' containing counts of names by race. Any of the following named elements 
#' are allowed: "surname", "first", "middle". When present, the objects must 
#' follow the same structure as \code{last_c}, \code{first_c},
#'\code{mid_c}, respectively.
#' @param names.to.use One of 'surname', 'surname, first', or  'surname, first,
#'  middle'. Defaults to 'surname'.
#' @param race.init Vector of initial race for each observation in voter.file.
#' Must be an integer vector, with 1=white, 2=black, 3=hispanic, 4=asian, and 
#' 5=other. Defaults to values obtained using \code{model="BISG_surname"}.
#' @param control List of control arguments. For \code{model = "lBISG"}, a
#' list from \code{\link{lbisg_control}}. For \code{model = "fBISG"}, a list including
#' \describe{
#'   \item{iter}{Number of MCMC iterations. Defaults to 1000.}
#'   \item{burnin}{Number of iterations discarded as burnin. Defaults to half of \code{iter}.}
#'   \item{verbose}{Print progress information. Defaults to \code{TRUE}.}
#'   \item{me.correct}{Boolean. Should the model correct measurement error for \code{races|geo}? Defaults to \code{TRUE}.}
#'   \item{seed}{RNG seed. If \code{NULL}, a seed is generated and returned as an attribute for reproducibility.}
#' }
#'
#' @return Output will be an object of class \code{data.frame}. It will
#'  consist of the original user-input \code{voter.file} with additional columns with
#'  predicted probabilities for each of the five major racial categories:
#'  \code{\var{pred.whi}} for White,
#'  \code{\var{pred.bla}} for Black,
#'  \code{\var{pred.his}} for Hispanic/Latino,
#'  \code{\var{pred.asi}} for Asian/Pacific Islander, and
#'  \code{\var{pred.oth}} for Other/Mixed.
#'
#' @examples
#' \donttest{
#' #' data(voters)
#' try(predict_race(voter.file = voters, surname.only = TRUE))
#' \dontrun{
#' try(predict_race(voter.file = voters, census.geo = "tract"))
#' }
#' \dontrun{
#' try(predict_race(
#'   voter.file = voters, census.geo = "place", year = "2020"))
#' }
#' \dontrun{
#' CensusObj <- try(get_census_data(state = c("NY", "DC", "NJ")))
#' try(predict_race(
#'   voter.file = voters, census.geo = "tract", census.data = CensusObj)
#'   )
#' }
#' \dontrun{
#' CensusObj2 <- try(get_census_data(state = c("NY", "DC", "NJ"), age = T, sex = T))
#' try(predict_race(
#'   voter.file = voters, census.geo = "tract", census.data = CensusObj2, age = T, sex = T))
#' }
#' \dontrun{
#' CensusObj3 <- try(get_census_data(state = c("NY", "DC", "NJ"), census.geo = "place"))
#' try(predict_race(voter.file = voters, census.geo = "place", census.data = CensusObj3))
#' }
#' }

#' @export

predict_race <- function(
    voter.file,
    census.surname = NULL,
    name_source = c("mixed", "census_only", "vf_only"),
    surname.only = FALSE,
    census.geo = c("tract", "block", "block_group", "county", "place", "zcta"),
    census.key = Sys.getenv("CENSUS_API_KEY"),
    census.data = NULL,
    age = FALSE,
    sex = FALSE,
    year = "2020",
    party = NULL,
    retry = 3,
    return.unmatched = FALSE,
    impute.missing = TRUE,
    unmatched.fill = getOption("wru.unmatched_fill", "mean"),
    skip_bad_geos = FALSE,
    use.counties = FALSE,
    model = "BISG",
    race.init = NULL,
    name.dictionaries = NULL,
    names.to.use = "surname",
    control = NULL,
    ebisg.model = "intfloat/multilingual-e5-large",
    lists = NULL
) {

  message("Predicting race for ", year)

  ## unmatched.fill is read by merge_names() and the fBISG sampler through the
  ## wru.unmatched_fill option; set it for this call only.
  unmatched.fill <- match.arg(unmatched.fill, c("mean", "uniform", "flat"))
  if (unmatched.fill == "flat") unmatched.fill <- "uniform"  # earlier name, kept as an alias
  old_fill <- options(wru.unmatched_fill = unmatched.fill)
  on.exit(options(old_fill), add = TRUE)

  ## `party` is not consumed by any of the current models. Warn rather than
  ## accept it silently, so a caller expecting party-conditioned priors is not
  ## misled by predictions that ignored the argument entirely.
  if (!is.null(party)) {
    warning(
      "`party` is not used by the BISG, fBISG or eBISG models and has no ",
      "effect on predictions. It was only used by the pre-2.0 implementation. ",
      "Predictions returned here are not conditioned on party registration."
    )
  }

  ## Check model type
  if (!(model %in% c("BISG", "fBISG", "eBISG", "lBISG"))) {
    stop(
      paste0(
        "'model' must be one of 'BISG' (for standard BISG results, or results",
        " with all name data without error correction), 'fBISG' (for the",
        " fully Bayesian/error correction model that accommodates all name data),",
        " 'eBISG' (for embedding-supplemented BISG), or 'lBISG' (for list-powered BISG)."
      )
    )
  }
  if (model == "lBISG") {
    if (is.null(lists)) {
      stop("model = 'lBISG' requires 'lists': a named list of surname vectors by race group.")
    }
    if (isTRUE(surname.only)) {
      stop("model = 'lBISG' requires geography. ",
           "Set surname.only = FALSE and supply census.geo.")
    }
  }
  
  ## The fBISG sampler uses race-by-geography counts only, so it cannot
  ## condition on age or sex. Refuse the combination rather than return
  ## predictions that ignore the request.
  if (model == "fBISG" && (isTRUE(age) || isTRUE(sex))) {
    stop(
      "`age` and `sex` are not supported when model = 'fBISG': fBISG ",
      "predictions are not conditioned on age or sex. Set both to FALSE, ",
      "or use model = 'BISG'."
    )
  }

  if (any(toupper(unique(voter.file$state)) %in% c("AS","GU","MP","PR","VI"))) {
    stop(
      paste0(
        "The wru package does not support US territories", 
        " please filter these from your voter.file data")
    )
  }
  
  census.geo <- tolower(census.geo)
  census.geo <- rlang::arg_match(census.geo)

  name_source <- rlang::arg_match(name_source)
  name_source <- resolve_name_source(name_source, census.surname)

  # block_group is missing, pull from block
  if((surname.only == FALSE) && !(missing(census.geo)) && (census.geo == "block_group") && !("block_group" %in% names(voter.file))) {
    voter.file$block_group <- substring(voter.file$block, 1, 1)
  }
  
  # Adjust voter.file with caseid for ordering at the end
  voter.file$caseid <- seq_len(nrow(voter.file))
  
  if (surname.only == FALSE && is.null(census.data)) {
    # Otherwise predict_race_new and predict_race_me will both
    # attempt to pull census_data
    census.key <- validate_key(census.key)
    voter.file$state <- toupper(voter.file$state)
    states <- unique(voter.file$state)
    county.list <- split(voter.file$county, voter.file$state)
    county.list <- lapply(county.list, function(x) unique(x))
    census.data <- get_census_data(
      census.key, states, age, 
      sex, year, census.geo, 
      retry, county.list
    )
  }
  
  if (model == "lBISG") {
    preds <- predict_race_lbisg(
      voter.file = voter.file,
      lists = lists,
      names.to.use = names.to.use,
      year = year,
      census.geo = census.geo,
      census.key = census.key,
      census.data = census.data,
      retry = retry,
      use.counties = use.counties,
      skip_bad_geos = skip_bad_geos,
      control = control
    )
  } else if (model == "eBISG") {
    if (isTRUE(surname.only)) {
      warning("eBISG surname-only mode: embedding predictions will be used for unmatched surnames.")
    }
    preds <- predict_race_embedding(
      voter.file = voter.file,
      names.to.use = names.to.use,
      year = year,
      age = age, sex = sex,
      census.geo = census.geo,
      census.key = census.key,
      name.dictionaries = name.dictionaries,
      surname.only = surname.only,
      census.data = census.data,
      retry = retry,
      impute.missing = impute.missing,
      skip_bad_geos = skip_bad_geos,
      name_source = name_source,
      use.counties = use.counties,
      ebisg.model = ebisg.model
    )
  } else if((model == "BISG") | (surname.only==TRUE)){
    if((surname.only==TRUE) & (model == "fBISG")){
      warning("Surname-only model only available with model = BISG.")
    }
    preds <- predict_race_new(voter.file = voter.file,
                              names.to.use = names.to.use,
                              year = year,
                              age = age, sex = sex, # not implemented, default to F
                              census.geo = census.geo,
                              census.key = census.key,
                              name.dictionaries = name.dictionaries,
                              surname.only=surname.only,
                              census.data = census.data,
                              retry = retry,
                              impute.missing = impute.missing,
                              skip_bad_geos = skip_bad_geos,
                              name_source = name_source,
                              use.counties = use.counties)
  } else {
    ctrl <- list(
      iter = 1000,
      thin = 1,
      verbose = TRUE,
      seed = sample(1:1000, 1) 
    )
    ctrl$burnin <- floor(ctrl$iter / 2)
    ctrl[names(control)] <- control
    ctrl$usr_seed <- ifelse(is.null(control$seed), FALSE, TRUE)

    ## fBISG cannot initialize or sample rows whose geography is absent from the
    ## census data. When skip_bad_geos = TRUE, drop those rows up front (using
    ## the same check census_helper applies) so the BISG-derived race.init and
    ## predict_race_me operate on an identical, aligned set of rows (#163).
    if (isTRUE(skip_bad_geos) && surname.only == FALSE) {
      kept <- suppressMessages(census_helper_new(
        key = census.key, voter.file = voter.file, states = "all",
        geo = census.geo, age = age, sex = sex, year = year,
        census.data = census.data, retry = retry,
        use.counties = use.counties, skip_bad_geos = TRUE
      ))
      n_dropped <- nrow(voter.file) - nrow(kept)
      if (n_dropped > 0) {
        message(n_dropped, " record(s) dropped: geographies not found in census data (skip_bad_geos = TRUE).")
        voter.file <- voter.file[voter.file$caseid %in% kept$caseid, , drop = FALSE]
      }
    }

    if (is.null(race.init)) {
      if(ctrl$verbose){
        message("Using `predict_race` to obtain initial race prediction priors with BISG model")
      }

      race.init <-  predict_race(voter.file = voter.file,
                                 names.to.use = names.to.use,
                                 year = year,
                                 age = age, sex = sex, # not implemented, default to F
                                 census.geo = census.geo,
                                 census.key = census.key,
                                 name.dictionaries = name.dictionaries,
                                 surname.only=surname.only,
                                 census.data = census.data,
                                 retry = retry,
                                 impute.missing = TRUE,
                                 skip_bad_geos = skip_bad_geos,
                                 name_source = name_source,
                                 use.counties = use.counties,
                                 model = "BISG",
                                 control = list(verbose=FALSE))

      race.init <- max.col(
        race.init[, paste0("pred.", c("whi", "bla", "his", "asi", "oth"))],
        ties.method = "random"
      )
    }
    if (any(is.na(race.init))) {
      stop("Some initial race values are NA.\n
         If you didn't provide initial values, check the results of calling predict_race() on the voter.file you want me to work on.\n
         The most likely reason for getting a missing race prediction is having a geolocation that does not match \n 
         locations on the census. If this problem persists, try impute.missing = TRUE or model = fBISG.")
    }
    
    preds <- predict_race_me(voter.file = voter.file,
                             names.to.use = names.to.use,
                             year = year,
                             census.geo = census.geo,
                             census.key = census.key,
                             name.dictionaries = name.dictionaries,
                             surname.only = surname.only,
                             census.data = census.data, retry = retry,
                             impute.missing = impute.missing,
                             name_source = name_source,
                             use.counties = use.counties, race.init = race.init,
                             ctrl = ctrl)
  }
  seed_attr <- attr(preds, "RNGseed")
  lbisg_attr <- attr(preds, "lbisg")

  ## Match flags are computed once, here, from a single merge_names pass rather
  ## than inside each predictor. This guarantees the same matched/unmatched
  ## definition regardless of `model`, so flags are comparable across models and
  ## name selections. merge_names only needs the name columns; impute.missing is
  ## forced FALSE so the flags reflect dictionary matches, not imputed fills.
  if (return.unmatched) {
    flags <- suppressMessages(merge_names(
      voter.file = voter.file,
      namesToUse = names.to.use,
      name_source = name_source,
      year = year,
      table.surnames = name.dictionaries[["surname"]],
      table.first = name.dictionaries[["first"]],
      table.middle = name.dictionaries[["middle"]],
      clean.names = TRUE,
      impute.missing = FALSE,
      return.unmatched = TRUE
    ))
    flag_cols <- grep("_matched$", names(flags), value = TRUE)
    preds <- merge(preds, flags[, c("caseid", flag_cols)], by = "caseid", sort = FALSE)
  }

  preds <- preds[order(preds$caseid),setdiff(names(preds), "caseid")]
  attr(preds, "RNGseed") <- seed_attr
  if (!is.null(lbisg_attr)) attr(preds, "lbisg") <- lbisg_attr
  preds
}


