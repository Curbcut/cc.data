#' Get census vectors table for a given set of vectors
#'
#' Given a set of census vectors, this function retrieves the corresponding
#' entries and the parent entries in the census vectors table. The output is a
#' data frame with one row per variable and several columns with information
#' about the variable.
#'
#' @param census_vectors <`character`> One or more vectors from
#' \code{\link[cc.data]{census_vectors}}
#'
#' @return A data frame with the same columns as the census vectors table, but
#' filtered to include only the variables specified in \code{census_vectors} and
#' their parent vectors.
#' @export
census_get_vectors_table <- function(census_vectors) {
  # Get the variable code of the parent vectors
  all_vectors <- census_add_parent_vectors(census_vectors)

  # Output the full table
  census_vectors_table <- cc.data::census_vectors_table[
    cc.data::census_vectors_table$var_code %in% all_vectors,
  ]

  return(census_vectors_table)
}

#' Add parent vectors to a set of census vectors
#'
#' Given a set of census vectors, this function retrieves the corresponding
#' parent vectors from the census vectors table and adds them to the output.
#'
#' @param census_vectors <`character`> One or more vectors from
#' \code{\link[cc.data]{census_vectors}}
#'
#' @return A character vector with the same elements as \code{census_vectors},
#' but also including the parent vectors of those elements, if any.
#' @export
census_add_parent_vectors <- function(census_vectors) {
  # Get the variable code of the parent vectors
  parent_vecs <-
    cc.data::census_vectors_table$parent_vec[
      cc.data::census_vectors_table$var_code %in% census_vectors
    ]

  # Make a vector of both the interested vectors with the parents
  all_vectors <- unique(c(census_vectors, parent_vecs))
  all_vectors <- all_vectors[!is.na(all_vectors)]

  # Return both the census_vectors with the parent vectors in the same string
  return(all_vectors)
}

#' Add up the vectors that make one census variable
#'
#' Some census variables are the sum of several StatCan vectors (walked + biked,
#' the age groups of a wider bracket). Where StatCan suppressed every vector for
#' an area, the sum is `NA`, not 0: a suppressed area has no data, and 0 would
#' read as a real count. Where only some vectors are `NA`, the known ones are
#' added. StatCan suppresses a whole profile at once, so a partial `NA` is rare,
#' and dropping the known part would lose data. The same rule holds in cc.pipe's
#' aggregate views (cc.pipe PR #82).
#'
#' @param parts <`data.frame`> One numeric column per vector, one row per area.
#'
#' @return A numeric vector, one value per row of `parts`.
#' @keywords internal
census_sum_parts <- function(parts) {
  parts <- as.matrix(parts)
  out <- rowSums(parts, na.rm = TRUE)
  out[rowSums(!is.na(parts)) == 0L] <- NA_real_
  out
}
