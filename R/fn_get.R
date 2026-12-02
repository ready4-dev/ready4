#' Get badge urls
#' @description get_badge_urls() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get badge urls. The function returns Badge urls (a list).
#' @param pkg_nm_1L_chr Package name (a character vector of length one)
#' @param project_badges_url_1L_chr Project badges url (a character vector of length one), Default: 'https://img.shields.io/badge/ready4'
#' @param url_stub_1L_chr Url stub (a character vector of length one), Default: 'https://ready4-dev.github.io/'
#' @return Badge urls (a list)
#' @rdname get_badge_urls
#' @export
#' @importFrom rvest read_html html_elements html_attr
#' @keywords internal
get_badge_urls <- function (pkg_nm_1L_chr, project_badges_url_1L_chr = "https://img.shields.io/badge/ready4",
    url_stub_1L_chr = "https://ready4-dev.github.io/")
{
    images_xx <- get_gracefully(paste0(url_stub_1L_chr, pkg_nm_1L_chr,
        "/index.html"), fn = rvest::read_html, not_chr_1L_lgl = TRUE)
    if (!is.null(images_xx)) {
        images_chr <- images_xx %>% rvest::html_elements("img") %>%
            rvest::html_attr("src")
        badge_urls_ls <- list(ready4_1L_chr = images_chr[images_chr %>%
            startsWith(project_badges_url_1L_chr)], zenodo_1L_chr = images_chr[images_chr %>%
            startsWith("https://zenodo.org/badge/DOI/")])
        if (identical(badge_urls_ls$ready4_1L_chr, character(0))) {
            badge_urls_ls <- get_badge_urls(paste0(pkg_nm_1L_chr,
                "/dev"), project_badges_url_1L_chr = project_badges_url_1L_chr,
                url_stub_1L_chr = url_stub_1L_chr)
        }
    }
    else {
        badge_urls_ls <- NULL
    }
    return(badge_urls_ls)
}
#' Get badges lookup table
#' @description get_badges_lup() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get badges lookup table. The function returns Ready4 badges (a lookup table).
#' @param ends_with_1L_chr Ends with (a character vector of length one), Default: 'ready4_badges_lup.RDS'
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @return Ready4 badges (a lookup table)
#' @rdname get_badges_lup
#' @export
#' @importFrom piggyback pb_download_url
#' @keywords internal
get_badges_lup <- function (ends_with_1L_chr = "ready4_badges_lup.RDS", gh_repo_1L_chr = "ready4-dev/ready4",
    gh_tag_1L_chr = "Documentation_0.0")
{
    ready4_badges_lup <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        ready4_badges_lup <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
            endsWith(ends_with_1L_chr)], not_chr_1L_lgl = TRUE)
    }
    return(ready4_badges_lup)
}
#' Get class extensions
#' @description get_cls_extensions() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get class extensions. The function returns Class extensions (a tibble).
#' @param pkg_extensions_tb Package extensions (a tibble)
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @param source_1L_chr Source (a character vector of length one), Default: c('pkgdown', 'rds')
#' @param url_stub_1L_chr Url stub (a character vector of length one), Default: 'https://ready4-dev.github.io/'
#' @param validate_1L_lgl Validate (a logical vector of length one), Default: FALSE
#' @return Class extensions (a tibble)
#' @rdname get_cls_extensions
#' @export
#' @importFrom piggyback pb_download_url
#' @importFrom tibble as_tibble
#' @importFrom dplyr arrange filter select
#' @importFrom purrr map_dfr
#' @importFrom rvest read_html html_elements html_text2
#' @importFrom stringi stri_replace_last_fixed
#' @keywords internal
get_cls_extensions <- function (pkg_extensions_tb, gh_repo_1L_chr = "ready4-dev/ready4",
    gh_tag_1L_chr = "Documentation_0.0",
    source_1L_chr = c("pkgdown", "rds"),
    url_stub_1L_chr = "https://ready4-dev.github.io/",
    validate_1L_lgl = FALSE)
{
  source_1L_chr <- match.arg(source_1L_chr)
  cls_extensions_tb <- NULL

  if (source_1L_chr == "pkgdown") {

    cls_extensions_tb <- pkg_extensions_tb$pt_ns_chr %>%
      unique() %>%
      purrr::map_dfr(
        ~ get_pkgdown_classes_tb(
          pkg_nm_1L_chr = .x,
          url_stub_1L_chr = url_stub_1L_chr
        )
      )

  } else {

    dmt_urls_xx <- get_gracefully(
      NULL,
      fn = piggyback::pb_download_url,
      args_ls = list(
        repo = gh_repo_1L_chr,
        tag = gh_tag_1L_chr,
        .token = ""
      ),
      not_chr_1L_lgl = FALSE
    )

    if (!is.null(dmt_urls_xx)) {

      dmt_urls_chr <- dmt_urls_xx

      cls_extensions_tb <- get_gracefully(
        dmt_urls_chr[
          endsWith(
            dmt_urls_chr,
            "classes_lup.RDS"
          )
        ],
        not_chr_1L_lgl = TRUE
      )

    }
    cls_extensions_tb <- cls_extensions_tb %>% tibble::as_tibble() %>%
      dplyr::filter(.data$pt_ns_chr %in%  pkg_extensions_tb$pt_ns_chr) %>%
      dplyr::select("type_chr", "pt_ns_chr", "old_class_lgl")
  }
    if (!is.null(cls_extensions_tb)) {
        cls_extensions_tb <- cls_extensions_tb %>% dplyr::arrange(.data$pt_ns_chr)
        if (source_1L_chr != "pkgdown" & validate_1L_lgl) {
            cls_extensions_tb <- cls_extensions_tb$pt_ns_chr %>%
                unique() %>% purrr::map_dfr(~{
                url_1L_chr <- paste0(url_stub_1L_chr, .x, "/reference/index",
                  ".html")
                allowable_xx <- get_gracefully(url_1L_chr, fn = rvest::read_html,
                  not_chr_1L_lgl = TRUE)
                if (!is.null(allowable_xx)) {
                  # allowable_chr <- allowable_xx %>% rvest::html_elements("a") %>%
                  #   rvest::html_text2()
                  allowable_chr <- allowable_xx %>%
                    rvest::html_elements(
                      "a[href*='reference/']"
                    ) %>%
                    rvest::html_text2()

                  allowable_chr <- allowable_chr[(allowable_chr %>%
                    endsWith("-class") | allowable_chr %>% startsWith(.x)) &
                    allowable_chr != .x] %>% stringi::stri_replace_last_fixed("-class",
                    "") %>% stringi::stri_replace_last_fixed("()",
                    "")
                  cls_extensions_tb %>% dplyr::filter(.data$pt_ns_chr ==
                    .x) %>% dplyr::filter(.data$type_chr %in%
                    allowable_chr)
                }
                else {
                  NULL
                }
            })
        }
        if (nrow(cls_extensions_tb) == 0) {
            cls_extensions_tb <- NULL
        }
    }
    return(cls_extensions_tb)
}
#' Get datasets tibble
#' @description get_datasets_tb() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get datasets tibble. The function returns Datasets (a tibble).
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @param rds_fl_name_1L_chr Rds file name (a character vector of length one), Default: 'datasets_tb'
#' @return Datasets (a tibble)
#' @rdname get_datasets_tb
#' @export
#' @importFrom piggyback pb_download_url
#' @keywords internal
#' @example man/examples/get_datasets_tb.R
get_datasets_tb <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0",
    rds_fl_name_1L_chr = "datasets_tb")
{
    datasets_tb <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        datasets_tb <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
            endsWith(paste0(rds_fl_name_1L_chr, ".RDS"))], not_chr_1L_lgl = TRUE)
    }
    return(datasets_tb)
}
#' Get digits from text
#' @description get_digits_from_text() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get digits from text. The function returns Digits (a character vector).
#' @param text_1L_chr Text (a character vector of length one)
#' @return Digits (a character vector)
#' @rdname get_digits_from_text
#' @export
#' @keywords internal
get_digits_from_text <- function (text_1L_chr)
{
    fn_attribution_1L_chr <- "This function is based on: http://stla.github.io/stlapblog/posts/Numextract.html"
    digits_chr <- unlist(regmatches(text_1L_chr, gregexpr("[[:digit:]]+\\.*[[:digit:]]*",
        text_1L_chr)))
    return(digits_chr)
}
#' Get dataverse files urls
#' @description get_dv_fls_urls() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get dataverse files urls. The function returns Urls (a character vector).
#' @param file_nms_chr File names (a character vector)
#' @param dv_ds_nm_1L_chr Dataverse dataset name (a character vector of length one)
#' @param dv_url_pfx_1L_chr Dataverse url prefix (a character vector of length one), Default: character(0)
#' @param server_1L_chr Server (a character vector of length one), Default: Sys.getenv("DATAVERSE_SERVER")
#' @param key_1L_chr Key (a character vector of length one), Default: NULL
#' @return Urls (a character vector)
#' @rdname get_dv_fls_urls
#' @export
#' @importFrom dataverse dataset_files
#' @importFrom purrr map_chr
#' @keywords internal
get_dv_fls_urls <- function (file_nms_chr, dv_ds_nm_1L_chr, dv_url_pfx_1L_chr = character(0),
    server_1L_chr = Sys.getenv("DATAVERSE_SERVER"), key_1L_chr = NULL)
{
    if (identical(dv_url_pfx_1L_chr, character(0)))
        dv_url_pfx_1L_chr <- paste0("https://", server_1L_chr,
            "/api/access/datafile/")
    ds_ls <- get_gracefully(dv_ds_nm_1L_chr, fn = dataverse::dataset_files,
        args_ls = list(key = key_1L_chr, server = server_1L_chr),
        not_chr_1L_lgl = TRUE)
    if (!is.null(ds_ls)) {
        all_items_chr <- purrr::map_chr(ds_ls, ~.x$label)
        urls_chr <- file_nms_chr %>% purrr::map_chr(~{
            idx_1L_int <- which(all_items_chr == .x)
            if (identical(idx_1L_int, integer(0))) {
                NA_character_
            }
            else {
                paste0(dv_url_pfx_1L_chr, ds_ls[[idx_1L_int]]$dataFile$id)
            }
        })
    }
    else {
        urls_chr <- NULL
    }
    return(urls_chr)
}
#' Get examples
#' @description get_examples() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get examples. The function returns Examples (a character vector).
#' @param vignettes_chr Vignettes (a character vector)
#' @param term_1L_chr Term (a character vector of length one)
#' @return Examples (a character vector)
#' @rdname get_examples
#' @export
#' @importFrom purrr map_chr discard
#' @importFrom stringr str_match str_detect
#' @importFrom rvest read_html html_elements html_text2
#' @keywords internal
get_examples <- function(vignettes_chr,
                         term_1L_chr)
{
  if (is.na(vignettes_chr[1])) {

    examples_chr <- ""

  } else {

    examples_chr <- vignettes_chr %>%
      purrr::map_chr(~{

        vignette_url <- stringr::str_match(
          .x,
          'href="([^"]+)"'
        )[, 2]

        code_xx <- get_gracefully(
          vignette_url,
          fn = rvest::read_html,
          not_chr_1L_lgl = TRUE
        )

        if (!is.null(code_xx)) {

          code_chr <- code_xx %>%
            rvest::html_elements( "pre code, .sourceCode code") %>%
            rvest::html_text2()

          ifelse(
            stringr::str_detect(
              paste(code_chr,
                    collapse = "\n"),
              paste0(term_1L_chr,
                     "\\(")
            ),
            .x,
            NA_character_
          )

        } else {

          NA_character_

        }

      }) %>%
      purrr::discard(is.na)

    if (identical(character(0),
                  examples_chr))
      examples_chr <- ""

  }

  return(examples_chr)
}

#' Get excluded repositories
#' @description get_excluded_repos() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get excluded repositories. The function returns Exclude (a character vector).
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @return Exclude (a character vector)
#' @rdname get_excluded_repos
#' @export
#' @importFrom piggyback pb_download_url
#' @keywords internal
get_excluded_repos <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0")
{
    exclude_chr <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        if (any(dmt_urls_chr %>% endsWith("exclude_chr.RDS"))) {
            exclude_chr <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
                endsWith("exclude_chr.RDS")], not_chr_1L_lgl = FALSE)
        }
        else {
            exclude_chr <- character(0)
        }
    }
    return(exclude_chr)
}
#' Get file extension
#' @description get_fl_extension() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get file extension. The function returns Extension (a character vector of length one).
#' @param path_1L_chr Path (a character vector of length one)
#' @return Extension (a character vector of length one)
#' @rdname get_fl_extension
#' @export
#' @keywords internal
get_fl_extension <- function (path_1L_chr)
{
    acknowledgement_1L_chr <- "This function is a minor rephrasing of tools::file_ext"
    index_1L_int <- regexpr("\\.([[:alnum:]]+)$", path_1L_chr)
    extension_1L_chr <- ifelse(index_1L_int > -1L, substring(path_1L_chr,
        index_1L_int + 1L), "")
    return(extension_1L_chr)
}
#' Get file identity from dataverse list
#' @description get_fl_id_from_dv_ls() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get file identity from dataverse list. The function returns Identity (a character vector of length one).
#' @param ds_ls Dataset (a list)
#' @param fl_nm_1L_chr File name (a character vector of length one)
#' @param nms_chr Names (a character vector), Default: 'NA'
#' @return Identity (a character vector of length one)
#' @rdname get_fl_id_from_dv_ls
#' @export
#' @importFrom purrr map_chr
#' @importFrom tibble as_tibble
#' @keywords internal
get_fl_id_from_dv_ls <- function (ds_ls, fl_nm_1L_chr, nms_chr = NA_character_)
{
    if (is.na(nms_chr[1])) {
        nms_chr <- purrr::map_chr(ds_ls$files$filename, ~ifelse(is.na(.x),
            .y, .x))
    }
    if (fl_nm_1L_chr %in% nms_chr) {
        id_1L_chr <- get_from_lup_obj(ds_ls$files[, names(ds_ls$files) %>%
            unique()] %>% tibble::as_tibble(), match_var_nm_1L_chr = "filename",
            match_value_xx = fl_nm_1L_chr, target_var_nm_1L_chr = "id",
            evaluate_1L_lgl = FALSE)
    }
    else {
        id_1L_chr <- NA_character_
    }
    return(id_1L_chr)
}
#' Get file name from path
#' @description get_fl_nm_from_path() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get file name from path. The function returns File name (a character vector of length one).
#' @param path_1L_chr Path (a character vector of length one)
#' @return File name (a character vector of length one)
#' @rdname get_fl_nm_from_path
#' @export
#' @keywords internal
get_fl_nm_from_path <- function (path_1L_chr)
{
    acknowledgement_1L_chr <- "This function is a minor rephrasing of fs:path_file"
    missing_1L_lgl <- is.na(path_1L_chr)
    path_1L_chr[!missing_1L_lgl] <- basename(path_1L_chr[!missing_1L_lgl])
    fl_nm_1L_chr <- as.character(path_1L_chr)
    return(fl_nm_1L_chr)
}
#' Get a value from a lookup table
#' @description get_from_lup_obj() retrieves from a lookup table (a data.frame) the values in a target column for cases where values in a second column match a specified value.
#' @param data_lookup_tb Data lookup (a tibble)
#' @param match_value_xx Match value (an output object of multiple potential types)
#' @param match_var_nm_1L_chr Match variable name (a character vector of length one)
#' @param target_var_nm_1L_chr Target variable name (a character vector of length one)
#' @param evaluate_1L_lgl Evaluate (a logical vector of length one), Default: FALSE
#' @return Cell value (an output object of multiple potential types)
#' @rdname get_from_lup_obj
#' @export
#' @importFrom dplyr filter select pull
#' @importFrom rlang sym
#' @importFrom stringr str_detect str_locate str_sub
#' @example man/examples/get_from_lup_obj.R
get_from_lup_obj <- function (data_lookup_tb, match_value_xx, match_var_nm_1L_chr,
    target_var_nm_1L_chr, evaluate_1L_lgl = FALSE)
{
    return_object_ref <- data_lookup_tb %>% dplyr::filter(!!rlang::sym(match_var_nm_1L_chr) ==
        match_value_xx) %>% dplyr::select(!!target_var_nm_1L_chr) %>%
        dplyr::pull()
    if (evaluate_1L_lgl) {
        if (stringr::str_detect(return_object_ref, "::")) {
            colon_positions <- stringr::str_locate(return_object_ref,
                "::")
            namespace_ref <- stringr::str_sub(return_object_ref,
                start = 1, end = colon_positions[1, "start"] -
                  1)
            object_ref <- stringr::str_sub(return_object_ref,
                start = colon_positions[1, "end"] + 1)
            if (sum(stringr::str_detect(search(), paste0("package:",
                namespace_ref))) == 0) {
                namespace_ref_sym <- rlang::sym(namespace_ref)
                attachNamespace(namespace_ref)
                cell_value_xx <- get(x = object_ref, envir = as.environment(paste0("package:",
                  namespace_ref)))
                detach(paste0("package:", namespace_ref), character.only = TRUE)
            }
            else {
                cell_value_xx <- get(x = object_ref, envir = as.environment(paste0("package:",
                  namespace_ref)))
            }
        }
        else {
            cell_value_xx <- get(x = return_object_ref)
        }
    }
    else {
        cell_value_xx <- return_object_ref
    }
    return(cell_value_xx)
}
#' Get functions tibble
#' @description get_functions_tb() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get functions tibble. The function returns Functions (a tibble).
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @param return_1L_chr Return (a character vector of length one), Default: 'all'
#' @return Functions (a tibble)
#' @rdname get_functions_tb
#' @export
#' @importFrom piggyback pb_download_url
#' @importFrom dplyr filter select
#' @keywords internal
get_functions_tb <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0",
    return_1L_chr = "all")
{
    functions_tb <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        functions_tb <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
            endsWith("fn_types_lup.RDS")], not_chr_1L_lgl = TRUE)
        if (!is.null(functions_tb)) {
            if (return_1L_chr == "methods") {
                functions_tb <- functions_tb %>% dplyr::filter(.data$is_method_lgl)
            }
            if (return_1L_chr == "types") {
                functions_tb <- functions_tb %>% dplyr::filter(!.data$is_method_lgl)
            }
            functions_tb <- functions_tb %>% dplyr::select("fn_type_nm_chr",
                "fn_type_desc_chr")
        }
    }
    return(functions_tb)
}
#' Get generics
#' @description get_generics() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get generics. The function returns Generics (a character vector).
#' @param pkg_nm_1L_chr Package name (a character vector of length one), Default: 'ready4'
#' @param return_1L_chr Return (a character vector of length one), Default: 'all'
#' @param exclude_mthds_for_chr Exclude methods for (a character vector), Default: 'NA'
#' @param framework_only_1L_lgl Framework only (a logical vector of length one), Default: TRUE
#' @return Generics (a character vector)
#' @rdname get_generics
#' @export
#' @importFrom methods getGenerics
#' @importFrom purrr map_lgl map flatten_chr
#' @keywords internal
get_generics <- function (pkg_nm_1L_chr = "ready4", return_1L_chr = "all", exclude_mthds_for_chr = NA_character_,
    framework_only_1L_lgl = TRUE)
{
    generics_chr <- methods::getGenerics(paste0("package:", pkg_nm_1L_chr))@.Data
    generics_chr <- generics_chr[generics_chr %>% purrr::map_lgl(~{
        generic_1L_chr <- .x
        any(letters %>% purrr::map_lgl(~startsWith(generic_1L_chr,
            .x)))
    })]
    if (!is.na(exclude_mthds_for_chr[1])) {
        generics_chr <- setdiff(generics_chr, purrr::map(exclude_mthds_for_chr,
            ~get_methods(pkg_nm_1L_chr = pkg_nm_1L_chr, cls_nm_1L_chr = .x)) %>%
            purrr::flatten_chr() %>% unique())
    }
    if (framework_only_1L_lgl) {
        generics_chr <- setdiff(generics_chr, c("addNextMethod",
            "body<-", "cbind2", "coerce", "coerce<-", "initialize",
            "kronecker", "loadMethod", "rbind2", "show", "slotsFromS3"))
    }
    if (return_1L_chr == "core") {
        generics_chr <- generics_chr[tolower(generics_chr) ==
            generics_chr]
    }
    if (return_1L_chr == "extended")
        generics_chr <- generics_chr[tolower(generics_chr) !=
            generics_chr]
    if (return_1L_chr == "slot") {
        generics_chr <- generics_chr[endsWith(generics_chr, "Slot")]
    }
    return(generics_chr)
}
#' Get github repositories
#' @description get_gh_repos() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get github repositories. The function returns Repositories (a character vector).
#' @param org_1L_chr Organisation (a character vector of length one)
#' @return Repositories (a character vector)
#' @rdname get_gh_repos
#' @export
#' @importFrom gh gh
#' @keywords internal
get_gh_repos <- function (org_1L_chr)
{
    if (!requireNamespace("gh", quietly = TRUE)) {
        stop("gh package is required - please install it and rerun the last command.")
    }
    acknowledgement_1L_chr <- "This function is a minor rephrasing of natmanager::list_repo"
    repositories_ls <- get_gracefully(paste0("/orgs/", org_1L_chr,
        "/repos"), fn = gh::gh, args_ls = list(type = "public"),
        not_chr_1L_lgl = TRUE)
    if (!is.null(repositories_ls)) {
        repositories_chr <- vapply(repositories_ls, "[[", "",
            "name")
    }
    else {
        repositories_chr <- NULL
    }
    return(repositories_chr)
}
#' Get data from the internet with graceful failure
#'
#' @description get_gracefully() attempts to retrieve objects from the
#' internet but returns NULL and an informative message if there is no
#' internet connection or the specified resource could not be found.
#'
#' When fn is readRDS, files are first downloaded to a temporary file
#' before being read. This approach is more robust for resources hosted
#' on services such as GitHub releases.
#' @param url_1L_chr Url (a character vector of length one)
#' @param args_ls Arguments (a list), Default: NULL
#' @param fn Function (a function), Default: readRDS
#' @param not_chr_1L_lgl Not character vector (a logical vector of length one), Default: 'NA'
#' @param tests_chr Tests (a character vector), Default: character(0)
#' @return Object (an output object of multiple potential types)
#' @rdname get_gracefully
#' @export
#' @importFrom curl has_internet
#' @importFrom rlang exec
#' @importFrom purrr map_lgl
#' @importFrom stringr str_detect
#' @examplesIf interactive()
#'   # Likely execution time greater than current CRAN limit.
#' get_gracefully(paste0("https://github.com/ready4-dev/ready4/",
#'                       "releases/download/Documentation_0.0/ready4_badges_lup.RDS"))
#'   get_gracefully("DOES NOT EXIST")
#' if(requireNamespace("dataverse", quietly = TRUE)) {
#'   get_gracefully("https://doi.org/10.7910/DVN/RIQTKK", fn = dataverse::dataset_files,
#'                  args_ls = list(key = NULL, server = "dataverse.harvard.edu"))
#'     get_gracefully("https://doi.org/10.7910/DVN/RIQTKK", fn = dataverse::dataset_files,
#'                    args_ls = list(key = NULL, server = "DOES_NOT_EXIST"))
#'     get_gracefully("DOES_NOT_EXIST", fn = dataverse::dataset_files,
#'                    args_ls = list(key = NULL, server = "dataverse.harvard.edu"))
#'
#' }
#' if (requireNamespace("gh", quietly = TRUE)) {
#'   get_gracefully("/orgs/ready4-dev/repos", fn = gh::gh, args_ls=list(type = "public"))
#'       get_gracefully("DOES_NOT_EXIST", fn = gh::gh, args_ls=list(type = "public"))
#' }
#' if(requireNamespace("piggyback", quietly = TRUE)) {
#'   get_gracefully(NULL, fn = piggyback::pb_download_url,
#'                  args_ls = list(repo = "ready4-dev/ready4",
#'                                 tag = "Documentation_0.0",
#'                                 .token = ""))
#'     get_gracefully(NULL, fn = piggyback::pb_download_url,
#'                    args_ls = list(repo = "DOES_NOT_EXIST",
#'                                   tag = "DOES_NOT_EXIST",
#'                                   .token = ""))
#' }
#' if(requireNamespace("rvest", quietly = TRUE)) {
#'   get_gracefully("https://ready4-dev.github.io/ready4/index.html", fn=rvest::read_html)
#'     get_gracefully("DOES_NOT_EXIST", fn=rvest::read_html)
#' }
#'
#' if(requireNamespace("tidyRSS", quietly = TRUE)) {
#'   get_gracefully("https://github.com/ready4-dev/ready4/releases.atom",
#'                  fn = tidyRSS::tidyfeed)
#'     get_gracefully("DOES_NOT_EXIST", fn = tidyRSS::tidyfeed)
#' }
get_gracefully <- function(url_1L_chr,
                           args_ls = NULL,
                           fn = readRDS,
                           not_chr_1L_lgl = NA_character_,
                           tests_chr = character(0))
{

  if (is.na(not_chr_1L_lgl)) {
    is_chr_1L_lgl <- NA
    not_chr_1L_lgl <- FALSE
  } else {
    is_chr_1L_lgl <- !not_chr_1L_lgl
  }

  if (identical(tests_chr, character(0))) {

    tests_chr <- c(
      "504 Gateway Time-out",
      "HTTP status was '504",
      "cannot open the connection to ",
      "unknown input format",
      "Attempt to get feed was unsuccessful",
      "Not Found \\(HTTP 404\\)",
      "GitHub API error \\(404\\)",
      "Bad Request \\(HTTP 400\\)",
      "Cannot access release data for repo",
      "HTTP error 404",
      "Could not resolve host",
      "Could not parse",
      "does not exist in current working directory",
      "Could not retrieve Dataset ID from persistent identifier",
      "Unknown HTTP verb"
    )

  }

  if (!curl::has_internet()) {

    message("No internet connection.")

    object_xx <- invisible(NULL)

  } else {

    object_xx <- tryCatch({

      if (identical(fn, readRDS)) {

        if (!grepl("www.|http:|https:", url_1L_chr)) {

          stop(
            "Valid URL must be supplied if using readRDS to source an internet file."
          )

        }

        tmp_f <- tempfile(fileext = ".RDS")

        on.exit(
          unlink(tmp_f),
          add = TRUE
        )
        utils::download.file(
          url = url_1L_chr,
          destfile = tmp_f,
          mode = "wb",
          quiet = TRUE
        )

        readRDS(tmp_f)

      } else {

        rlang::exec(
          fn,
          url_1L_chr,
          !!!args_ls
        )

      }

    },
    error = function(e) {

      conditionMessage(e)

    })

    if (is.character(object_xx)) {

      if (any(
        tests_chr %>%
        purrr::map_lgl(
          ~ stringr::str_detect(
            object_xx[1],
            .x
          )
        )
      ) | not_chr_1L_lgl) {

        message(object_xx)

        object_xx <- invisible(NULL)

      } else {

        if (is.na(is_chr_1L_lgl)) {

          message(
            paste0(
              "A character string is being returned. ",
              "If this is not what you expected, it is likely ",
              "to be the error message produced when the ",
              "requested online resource has not been found. ",
              "Set the not_chr_1L_lgl argument to TRUE to ",
              "force a NULL return value when an internet ",
              "resource is not found."
            )
          )

        }

      }

    }

  }

  return(object_xx)

}

#'
#' Get hyperlink URL
#'
#' @description Extract the URL from an HTML anchor tag.
#'
#' @param x A character vector of length one containing an HTML anchor tag.
#'
#' @return A character vector of length one.
#'
#' @rdname get_href
#' @export
get_href <- function(x)
{
  stringr::str_match(
    x,
    'href="([^"]+)"'
  )[, 2]
}

#' Get libraries list
#' @description get_libraries_ls() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get libraries list. The function returns Libraries (a list).
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @return Libraries (a list)
#' @rdname get_libraries_ls
#' @export
#' @importFrom piggyback pb_download_url
#' @keywords internal
get_libraries_ls <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0")
{
    libraries_ls <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        if (any(dmt_urls_chr %>% endsWith("libraries_ls.RDS"))) {
            libraries_ls <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
                endsWith("libraries_ls.RDS")], not_chr_1L_lgl = TRUE)
        }
    }
    return(libraries_ls)
}
#' Get a table of ready4 libraries
#' @description get_libraries_tb() retrieves a tabular summary of ready4 libraries that have been developed within a specified GitHub organisation.
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @return Libraries (a tibble)
#' @rdname get_libraries_tb
#' @export
#' @importFrom piggyback pb_download_url
#' @example man/examples/get_libraries_tb.R
get_libraries_tb <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0")
{
    libraries_tb <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        if (any(dmt_urls_chr %>% endsWith("libraries_tb.RDS"))) {
            libraries_tb <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
                endsWith("libraries_tb.RDS")], not_chr_1L_lgl = TRUE)
        }
    }
    return(libraries_tb)
}

#'
#' Get hyperlink text
#'
#' @description Extract the displayed text from an HTML anchor tag.
#'
#' @param x A character vector of length one containing an HTML anchor tag.
#'
#' @return A character vector of length one.
#'
#' @rdname get_link_text
#' @export
get_link_text <- function(x)
{
  stringr::str_match(
    x,
    ">([^<]+)</a>"
  )[, 2]
}

#' Get manual urls
#' @description get_manual_urls() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get manual urls. The function returns Urls (a character vector).
#' @param pkg_nm_1L_chr Package name (a character vector of length one), Default: 'ready4'
#' @param pkg_url_1L_chr Package url (a character vector of length one), Default: 'https://ready4-dev.github.io/ready4/index.html'
#' @return Urls (a character vector)
#' @rdname get_manual_urls
#' @export
#' @importFrom rvest read_html html_elements html_attr
#' @importFrom purrr map_lgl
#' @keywords internal
get_manual_urls <- function (pkg_nm_1L_chr = "ready4", pkg_url_1L_chr = "https://ready4-dev.github.io/ready4/index.html")
{
    urls_xx <- get_gracefully(pkg_url_1L_chr, fn = rvest::read_html,
        not_chr_1L_lgl = TRUE)
    if (!is.null(urls_xx)) {
        urls_chr <- urls_xx %>% rvest::html_elements(".external-link") %>%
            rvest::html_attr("href")
        indcs_int <- urls_chr %>% purrr::map_lgl(~endsWith(.x,
            paste0(pkg_nm_1L_chr, "_User.pdf")) | endsWith(.x,
            paste0(pkg_nm_1L_chr, "_Developer.pdf"))) %>% which()
        urls_chr <- sort(urls_chr[indcs_int], decreasing = TRUE)
    }
    else {
        urls_chr <- NULL
    }
    return(urls_chr)
}
#' Get the methods associated with a ready4 model module
#' @description get_methods() retrieves the ready4 methods that are available for a specified ready4 model module.
#' @param pkg_nm_1L_chr Package name (a character vector of length one), Default: 'ready4'
#' @param cls_nm_1L_chr Class name (a character vector of length one), Default: 'Ready4'
#' @return Methods (a character vector)
#' @rdname get_methods
#' @export
#' @importFrom stringr str_detect str_remove_all
#' @example man/examples/get_methods.R
get_methods <- function (pkg_nm_1L_chr = "ready4", cls_nm_1L_chr = "Ready4")
{
    methods_chr <- showMethods(classes = "Ready4", printTo = FALSE)
    methods_chr <- methods_chr[which(methods_chr %>% stringr::str_detect(cls_nm_1L_chr)) -
        1]
    methods_chr <- methods_chr[which(methods_chr %>% stringr::str_detect(paste0("package ",
        pkg_nm_1L_chr)))] %>% stringr::str_remove_all("Function: ") %>%
        stringr::str_remove_all(paste0(" \\(package ", pkg_nm_1L_chr,
            "\\)"))
    return(methods_chr)
}
#' Get a table of methods associated with ready4 model modules
#' @description get_methods_tb() ingests 'methods_tb.RDS' (a table of methods associated with ready4 model modules) from a specified GitHub repository release.
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @return Methods (a tibble)
#' @rdname get_methods_tb
#' @export
#' @importFrom piggyback pb_download_url
#' @example man/examples/get_methods_tb.R
get_methods_tb <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0")
{
    methods_tb <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        methods_tb <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
            endsWith("methods_tb.RDS")], not_chr_1L_lgl = TRUE)
    }
    return(methods_tb)
}
#' Get a table of ready4 model modules
#' @description get_modules_tb() ingests 'modules_tb.RDS' (a table of ready4 model modules) from a specified GitHub repository release.
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @return Modules (a tibble)
#' @rdname get_modules_tb
#' @export
#' @importFrom piggyback pb_download_url
#' @example man/examples/get_modules_tb.R
get_modules_tb <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0")
{
    modules_tb <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        modules_tb <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
            endsWith("modules_tb.RDS")], not_chr_1L_lgl = TRUE)
    }
    return(modules_tb)
}
#' Get method titles
#' @description get_mthd_titles() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get method titles. The function returns Method titles (a character vector).
#' @param mthd_nms_chr Method names (a character vector)
#' @param pkg_nm_1L_chr Package name (a character vector of length one), Default: 'ready4'
#' @param path_1L_chr Path (a character vector of length one), Default: character(0)
#' @return Method titles (a character vector)
#' @rdname get_mthd_titles
#' @export
#' @importFrom purrr map_chr pluck
#' @importFrom stringr str_locate str_sub
#' @importFrom tools Rd_db
#' @keywords internal
get_mthd_titles <- function (mthd_nms_chr, pkg_nm_1L_chr = "ready4", path_1L_chr = character(0))
{
    mthd_titles_chr <- mthd_nms_chr %>% purrr::map_chr(~{
        mthd_nm_1L_chr <- .x
        df <- mthd_nm_1L_chr %>% stringr::str_locate("\\.")
        if (!is.na(df[[1, 1]])) {
            mthd_nm_1L_chr <- stringr::str_sub(mthd_nm_1L_chr,
                end = (df[[1, 1]] - 1))
        }
        if (!identical(path_1L_chr, character(0))) {
            dmtn_tb <- tools::Rd_db(dir = path_1L_chr)
        }
        else {
            dmtn_tb <- tools::Rd_db(pkg_nm_1L_chr)
        }
        gnrc_dmt_ls <- dmtn_tb %>% purrr::pluck(paste0(mthd_nm_1L_chr,
            "-methods.Rd"))
        ifelse(!is.null(gnrc_dmt_ls), gnrc_dmt_ls %>% purrr::pluck(1) %>%
            purrr::pluck(1) %>% as.vector(), mthd_nm_1L_chr)
    })
    return(mthd_titles_chr)
}

#'
#' Extract class metadata from a pkgdown reference index
#'
#' @description
#' get_pkgdown_classes_tb() extracts S3 and S4 class names from a pkgdown
#' reference index page and returns the results in a standardised tibble.
#'
#' S3 classes are identified from entries listed under the "S3 Classes"
#' heading and are recorded with old_class_lgl set to TRUE. S4 classes
#' are identified from entries listed under the "S4 Classes" heading
#' and are recorded with old_class_lgl set to FALSE.
#'
#' @param pkg_nm_1L_chr Package name (a character vector of length one).
#' @param url_stub_1L_chr URL stub (a character vector of length one),
#' Default: "https://ready4-dev.github.io/".
#'
#' @return A tibble with three columns:
#' \describe{
#'   \item{type_chr}{Class name.}
#'   \item{pt_ns_chr}{Package name.}
#'   \item{old_class_lgl}{Logical indicator of class type. TRUE denotes
#'   an S3 class and FALSE denotes an S4 class.}
#' }
#'
#' @details
#' The function constructs a pkgdown reference index URL of the form:
#'
#' \code{paste0(url_stub_1L_chr, pkg_nm_1L_chr, "/reference/index.html")}
#'
#' and extracts class metadata from the "S3 Classes" and "S4 Classes"
#' sections of that page.
#'
#' @rdname get_pkgdown_classes_tb
#' @export
#'
#' @importFrom rvest read_html html_elements html_text2
#' @importFrom stringr str_remove
#' @importFrom tibble tibble
#' @importFrom xml2 xml_parent xml_siblings
#' @examples
#' \dontrun{
#' get_pkgdown_classes_tb("ready4use")
#' get_pkgdown_classes_tb("replica")
#' }
#'
get_pkgdown_classes_tb <- function(pkg_nm_1L_chr,
                                   url_stub_1L_chr =
                                     "https://ready4-dev.github.io/")
{

  url_1L_chr <- paste0(
    url_stub_1L_chr,
    pkg_nm_1L_chr,
    "/reference/index.html"
  )

  html_xx <- get_gracefully(
    url_1L_chr,
    fn = rvest::read_html,
    not_chr_1L_lgl = TRUE
  )

  if (is.null(html_xx))
    return(NULL)

  h2_nodes <- html_xx %>%
    rvest::html_elements("h2")

  h2_titles_chr <- h2_nodes %>%
    rvest::html_text2()

  s3_idx <- which(
    h2_titles_chr == "S3 Classes"
  )

  s4_idx <- which(
    h2_titles_chr == "S4 Classes"
  )

  s3_chr <- character(0)

  s4_chr <- character(0)

  if (length(s3_idx) == 1) {

    s3_chr <- xml2::xml_parent(
      h2_nodes[s3_idx]
    ) %>%
      xml2::xml_siblings() %>%
      .[2] %>%
      rvest::html_elements("dt") %>%
      purrr::map_chr(
        ~ .x %>%
          rvest::html_element("a") %>%
          rvest::html_text2()
      ) %>%
      stringr::str_remove("\\(\\)$")


  }

  if (length(s4_idx) == 1) {

    s4_chr <- xml2::xml_parent(
      h2_nodes[s4_idx]
    ) %>%
      xml2::xml_siblings() %>%
      .[4] %>%
      rvest::html_elements("a") %>%
      rvest::html_text2() %>%
      stringr::str_subset("-class$") %>%
      stringr::str_remove("-class$")

  }

  dplyr::bind_rows(

    tibble::tibble(
      type_chr = s3_chr,
      pt_ns_chr = pkg_nm_1L_chr,
      old_class_lgl = TRUE
    ),

    tibble::tibble(
      type_chr = s4_chr,
      pt_ns_chr = pkg_nm_1L_chr,
      old_class_lgl = FALSE
    )

  )

}

#' Get ready4 module object slots
#' @description get_r4_obj_slots() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get ready4 module object slots. The function returns Slots (a character vector).
#' @param fn_name_1L_chr Function name (a character vector of length one)
#' @param package_1L_chr Package (a character vector of length one), Default: ''
#' @return Slots (a character vector)
#' @rdname get_r4_obj_slots
#' @export
#' @importFrom methods className getSlots
#' @importFrom purrr map_chr
#' @keywords internal
get_r4_obj_slots <- function (fn_name_1L_chr, package_1L_chr = "")
{
    slots_ls <- methods::className(fn_name_1L_chr, ifelse(package_1L_chr ==
        "", ".GlobalEnv", package_1L_chr)) %>% methods::getSlots()
    slots_chr <- purrr::map_chr(slots_ls, ~.x)
    return(slots_chr)
}
#' Get rds from dataverse
#' @description get_rds_from_dv() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get rds from dataverse. The function returns R object (an output object of multiple potential types).
#' @param file_nm_1L_chr File name (a character vector of length one)
#' @param dv_ds_nm_1L_chr Dataverse dataset name (a character vector of length one), Default: 'https://doi.org/10.7910/DVN/RIQTKK'
#' @param dv_url_pfx_1L_chr Dataverse url prefix (a character vector of length one), Default: character(0)
#' @param key_1L_chr Key (a character vector of length one), Default: NULL
#' @param not_chr_1L_lgl Not character vector (a logical vector of length one), Default: NA
#' @param server_1L_chr Server (a character vector of length one), Default: Sys.getenv("DATAVERSE_SERVER")
#' @return R object (an output object of multiple potential types)
#' @rdname get_rds_from_dv
#' @export
#' @importFrom dataverse dataset_files
#' @importFrom purrr map_chr
#' @importFrom stringi stri_replace_last_regex
#' @keywords internal
get_rds_from_dv <- function (file_nm_1L_chr, dv_ds_nm_1L_chr = "https://doi.org/10.7910/DVN/RIQTKK",
    dv_url_pfx_1L_chr = character(0), key_1L_chr = NULL, not_chr_1L_lgl = NA,
    server_1L_chr = Sys.getenv("DATAVERSE_SERVER"))
{
    if (identical(dv_url_pfx_1L_chr, character(0)))
        dv_url_pfx_1L_chr <- paste0("https://", server_1L_chr,
            "/api/access/datafile/")
    ds_ls <- get_gracefully(dv_ds_nm_1L_chr, fn = dataverse::dataset_files,
        args_ls = list(server = server_1L_chr, key = key_1L_chr),
        not_chr_1L_lgl = TRUE)
    if (!is.null(ds_ls)) {
        all_items_chr <- purrr::map_chr(ds_ls, ~.x$label) %>%
            stringi::stri_replace_last_regex("\\.RDS", "") %>%
            stringi::stri_replace_last_regex("\\.Rds", "") %>%
            stringi::stri_replace_last_regex("\\.rds", "")
        idx_1L_int <- which(all_items_chr == file_nm_1L_chr)
    }
    else {
        idx_1L_int <- integer(0)
    }
    if (identical(idx_1L_int, integer(0))) {
        r_object_xx <- NULL
    }
    else {
        r_object_xx <- get_gracefully(paste0(dv_url_pfx_1L_chr,
            ds_ls[[idx_1L_int]]$dataFile$id), not_chr_1L_lgl = not_chr_1L_lgl)
    }
    return(r_object_xx)
}
#' Get source code urls
#' @description get_source_code_urls() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get source code urls. The function returns Urls (a character vector).
#' @param pkg_nm_1L_chr Package name (a character vector of length one), Default: 'ready4'
#' @param pkg_url_1L_chr Package url (a character vector of length one), Default: 'https://ready4-dev.github.io/ready4/index.html'
#' @return Urls (a character vector)
#' @rdname get_source_code_urls
#' @export
#' @importFrom rvest read_html html_elements html_attr html_text
#' @keywords internal
get_source_code_urls <- function (pkg_nm_1L_chr = "ready4", pkg_url_1L_chr = "https://ready4-dev.github.io/ready4/index.html")
{
    urls_xx <- get_gracefully(pkg_url_1L_chr, fn = rvest::read_html,
        not_chr_1L_lgl = TRUE)
    if (!is.null(urls_xx)) {
        urls_chr <- urls_xx %>% rvest::html_elements(".external-link") %>%
            rvest::html_attr("href")
        indcs_int <- c(which((urls_xx %>% rvest::html_elements(".external-link") %>%
            rvest::html_text()) == "Browse source code"), which(startsWith(urls_chr,
            "https://doi.org/10.5281/zenodo.")))
        urls_chr <- urls_chr[indcs_int]
    }
    else {
        urls_chr <- NULL
    }
    return(urls_chr)
}
#' Get subroutine repositories
#' @description get_subroutine_repos() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get subroutine repositories. The function returns Subroutine repositories (a character vector).
#' @param gh_repo_1L_chr Github repository (a character vector of length one), Default: 'ready4-dev/ready4'
#' @param gh_tag_1L_chr Github tag (a character vector of length one), Default: 'Documentation_0.0'
#' @return Subroutine repositories (a character vector)
#' @rdname get_subroutine_repos
#' @export
#' @importFrom piggyback pb_download_url
#' @keywords internal
get_subroutine_repos <- function (gh_repo_1L_chr = "ready4-dev/ready4", gh_tag_1L_chr = "Documentation_0.0")
{
    subroutine_repos_chr <- NULL
    dmt_urls_xx <- get_gracefully(NULL, fn = piggyback::pb_download_url,
        args_ls = list(repo = gh_repo_1L_chr, tag = gh_tag_1L_chr,
            .token = ""), not_chr_1L_lgl = FALSE)
    if (!is.null(dmt_urls_xx)) {
        dmt_urls_chr <- dmt_urls_xx
        if (any(dmt_urls_chr %>% endsWith("subroutine_repos_chr.RDS"))) {
            subroutine_repos_chr <- get_gracefully(dmt_urls_chr[dmt_urls_chr %>%
                endsWith("subroutine_repos_chr.RDS")], not_chr_1L_lgl = FALSE)
        }
        else {
            subroutine_repos_chr <- character(0)
        }
    }
    return(subroutine_repos_chr)
}
#' Get table from local file
#' @description get_table_from_loc_file() is a Get function that extracts data from an object. Specifically, this function implements an algorithm to get table from local file. The function returns Table (an output object of multiple potential types).
#' @param path_1L_chr Path (a character vector of length one)
#' @param force_numeric_1L_lgl Force numeric (a logical vector of length one), Default: FALSE
#' @param force_tb_1L_lgl Force tibble (a logical vector of length one), Default: FALSE
#' @param heading_rows_1L_int Heading rows (an integer vector of length one), Default: 1
#' @return Table (an output object of multiple potential types)
#' @rdname get_table_from_loc_file
#' @export
#' @seealso [readr::read_csv()]
#' @seealso [readxl::read_excel()] and [readxl::read_xlsx()]
#' @importFrom rlang exec
#' @importFrom tibble as_tibble
#' @importFrom dplyr slice n mutate across
#' @importFrom tidyselect where
#' @keywords internal
get_table_from_loc_file <- function (path_1L_chr, force_numeric_1L_lgl = FALSE, force_tb_1L_lgl = FALSE,
    heading_rows_1L_int = 1L)
{
    file_type_1L_chr <- get_fl_extension(path_1L_chr)
    pkg_1L_chr <- switch(file_type_1L_chr, csv = "readr", xls = "readxl",
        xlsx = "readxl", RDS = NULL)
    if (!is.null(pkg_1L_chr)) {
        if (!requireNamespace(pkg_1L_chr, quietly = TRUE)) {
            stop(paste0(pkg_1L_chr, " package is required - please install it and rerun the last command."))
        }
    }
    fn <- switch(file_type_1L_chr, csv = readr::read_csv, xls = readxl::read_excel,
        xlsx = readxl::read_xlsx, RDS = readRDS)
    table_xx <- rlang::exec(fn, path_1L_chr)
    if (force_tb_1L_lgl)
        table_xx <- tibble::as_tibble(table_xx)
    if (heading_rows_1L_int > 1L)
        table_xx <- table_xx %>% dplyr::slice(heading_rows_1L_int:dplyr::n())
    if (force_numeric_1L_lgl) {
        table_xx <- table_xx %>% dplyr::mutate(dplyr::across(tidyselect::where(is.character),
            ~transform_chr_to_num(.x)))
    }
    return(table_xx)
}
