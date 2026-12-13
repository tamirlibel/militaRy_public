# Primo/Alma provider configuration helpers.

mp_get_primo_provider_registry <- function() {
  data.frame(
    provider_id = c("aul_primo", "usmcu_primo"),
    provider_name = c(
      "Air University Library Primo",
      "Marine Corps University Primo"
    ),
    base_url = c(
      "https://aul.primo.exlibrisgroup.com",
      "https://usmc.primo.exlibrisgroup.com"
    ),
    inst = c("01AUL_INST", "01USMCU_INST"),
    vid = c("01AUL_INST:AUL", "01USMCU_INST:USMC"),
    lang = c("en", "en"),
    alma_base_url = c(
      "https://na91.alma.exlibrisgroup.com",
      "https://na91.alma.exlibrisgroup.com"
    ),
    default_scope = c("browse_search", "browse_search"),
    default_tab = c("default_tab", "default_tab"),
    native_id_type = c("alma_mms_id", "alma_mms_id"),
    file_id_type = c("alma_file", "alma_file"),
    root_collection_id = c("8161006700006836", "8146690000005241"),
    root_collection_name = c("Air University Research", "MCU Student Papers"),
    default_raw_cache_dir = .mp_user_path("cache", c("aul_primo_raw_cache", "usmcu_primo_raw_cache")),
    default_delivery_cache_dir = .mp_user_path("cache", c("aul_delivery_cache", "usmcu_delivery_cache")),
    notes = c(
      "AUL Primo/Alma digital collections. Existing mp_aul_* functions use these values as their default provider configuration.",
      "USMCU Primo/Alma digital collections, including Marine Corps University student papers discovered from the LibGuides source map."
    ),
    stringsAsFactors = FALSE
  )
}

mp_available_primo_providers <- function() {
  mp_get_primo_provider_registry()$provider_id
}

mp_get_primo_provider_config <- function(provider = "aul_primo",
                                         overrides = NULL,
                                         as_list = FALSE) {
  provider <- .mp_match_arg(provider, mp_available_primo_providers(), "provider")
  config <- mp_get_primo_provider_registry()
  config <- config[config$provider_id == provider, , drop = FALSE]
  rownames(config) <- NULL

  if (!is.null(overrides)) {
    if (!is.list(overrides) || is.null(names(overrides)) || any(!nzchar(names(overrides)))) {
      stop("overrides must be a named list.", call. = FALSE)
    }
    unknown <- setdiff(names(overrides), names(config))
    if (length(unknown)) {
      stop(
        "Unknown Primo provider config override(s): ",
        paste(unknown, collapse = ", "),
        call. = FALSE
      )
    }
    for (name in names(overrides)) {
      value <- overrides[[name]]
      if (length(value) != 1L || is.na(value)) {
        stop("Override '", name, "' must be a single non-missing value.", call. = FALSE)
      }
      config[[name]] <- as.character(value)
    }
  }

  if (isTRUE(as_list)) {
    return(as.list(config[1L, , drop = TRUE]))
  }
  config
}

.mp_primo_provider_config_list <- function(provider = "aul_primo",
                                           overrides = NULL) {
  mp_get_primo_provider_config(
    provider = provider,
    overrides = overrides,
    as_list = TRUE
  )
}
