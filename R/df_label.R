#' Assign Dataset Label
#'
#' Assigns dataset label from a dataset level metadata to a given data frame.
#' This is stored in the 'label' attribute of the dataframe.
#'
#' @param metadata A metacore object or a data frame containing dataset level metadata. See 'Metadata'
#'   section for details.
#' @inheritParams xportr_length
#'
#' @return Data frame with label attributes.
#'
#' @section Metadata: The argument passed in the 'metadata' argument can either
#'   be a metacore object, or a data.frame containing the data listed below. If
#'   metacore is used, no changes to options are required.
#'
#'   For data.frame 'metadata' arguments two columns must be present:
#'
#'   1) Domain Name - passed as the 'xportr.df_domain_name' option. Default:
#'   "dataset". This is the column subset by the 'domain' argument in the
#'   function.
#'
#'   2) Label Name - passed as the 'xportr.df_label' option. Default:
#'   "label". Character values to update the 'label' attribute of the
#'   dataframe This is passed to `haven::write_xpt` to note the label.
#'
#' @export
#'
#' @examples
#' adsl <- data.frame(
#'   USUBJID = c(1001, 1002, 1003),
#'   SITEID = c(001, 002, 003),
#'   AGE = c(63, 35, 27),
#'   SEX = c("M", "F", "M")
#' )
#'
#' metadata <- data.frame(
#'   dataset = c("adsl", "adae"),
#'   label = c("Subject-Level Analysis", "Adverse Events Analysis")
#' )
#'
#' adsl <- xportr_df_label(adsl, metadata, domain = "adsl")
xportr_df_label <- function(.df,
                            metadata = NULL,
                            domain = NULL) {
  ## Common section to detect default arguments

  domain <- domain %||% attr(.df, "_xportr.df_arg_")
  if (!is.null(domain)) attr(.df, "_xportr.df_arg_") <- domain

  metadata <- metadata %||% attr(.df, "_xportr.df_metadata_")

  ## End of common section

  assert_data_frame(.df)
  .df <- group_data_check(.df, verbose = NULL)
  assert_string(domain, null.ok = TRUE)
  assert_metadata(metadata)

  domain_name <- getOption("xportr.df_domain_name")
  label_name <- getOption("xportr.df_label")

  if (inherits(metadata, "Metacore")) metadata <- metadata$ds_spec

  if (is.null(domain)) {
    abort(c(
      "`domain` must be supplied to assign a dataset label.",
      i = "Pass `domain` directly or set it with `xportr_metadata()`."
    ))
  }

  label <- metadata |>
    filter(!!sym(domain_name) == .env$domain) |>
    pull(!!sym(label_name))

  if (length(label) != 1) {
    abort(df_label_match_msg(label, domain, metadata[[domain_name]], domain_name))
  }

  label <- as.character(label)

  if (!test_string(label, max.chars = 40)) {
    abort("Length of dataset label must be 40 characters or less.")
  }

  if (grepl("[^[:ascii:]]", label, perl = TRUE)) {
    abort("`label` cannot contain any non-ASCII, symbol or special characters.")
  }

  attr(.df, "label") <- label

  .df
}

#' Build error message for a domain that does not match exactly one row
#'
#' @param label Vector of labels matched for `domain`.
#' @param domain Domain supplied by the user.
#' @param domains All values of the domain column in the metadata.
#' @param domain_name Name of the domain column in the metadata.
#'
#' @return A character vector suitable for `rlang::abort()`.
#' @noRd
df_label_match_msg <- function(label, domain, domains, domain_name) {
  if (length(label) == 0) {
    msg <- c(
      glue("Domain '{domain}' was not found in the '{domain_name}' column of the dataset metadata."),
      i = "Domain matching is case-sensitive."
    )
    near <- unique(domains[!is.na(domains) & toupper(domains) == toupper(domain)])
    if (length(near) > 0) {
      msg <- c(msg, i = glue("Did you mean '{near[[1]]}'?"))
    }
    return(msg)
  }

  c(
    glue(
      "Domain '{domain}' matched {length(label)} rows in the '{domain_name}' ",
      "column of the dataset metadata; expected exactly 1."
    ),
    i = "Remove duplicate rows so each domain has a single dataset label."
  )
}
