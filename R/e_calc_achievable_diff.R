#' Achievable difference
#'
#' Achievable difference = (Post - Pre) / (max - Pre), if Post - Pre > 0;
#' 0, if Post - Pre = 0; and (Post - Pre) / (Pre - min), if Post - Pre < 0.
#' Assume a Likert scale has min = 1 and max = 7.
#' Then, a student starting at a 5 and increasing by 1 unit get an achievable gain of 0.5,
#' while decreasing by 1 unit get an achievable loss of -0.25.
#' This recontextualizing the magnitude of the difference into
#' something meaningful relative to the starting point.
#'
#' @param Post        Post score
#' @param Pre         Pre  score
#' @param Min         Minimum possible score
#' @param Max         Maximum possible score
#'
#' @return diff_achivable difference relative to what was achievable
#' @export
#'
#' @examples
#' diff_achivable <-
#'   e_calc_achievable_diff(
#'     Post = c(1:7, 1:7)
#'   , Pre = c(rep(5, 7), rep(2, 7))
#'   , Min = 1
#'   , Max = 7
#'   )
e_calc_achievable_diff <-
  function(
    Post
  , Pre
  , Min = 1
  , Max = 5
  ) {

  diff <- Post - Pre
  #if (diff == 0) {diff_achivable <- 0}
  #if (diff >  0) {diff_achivable <- diff / (Max - Pre)}
  #if (diff <  0) {diff_achivable <- diff / (Pre - Min)}

  diff_achivable <-
    dplyr::case_when(
      diff == 0 ~ 0
    , diff >  0 ~ diff / (Max - Pre)
    , diff <  0 ~ diff / (Pre - Min)
    )


  return(diff_achivable)
} # e_calc_achievable_diff
