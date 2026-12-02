#' Wildlong
#'
#' @details This function transforms a dataframe of germination count data from WIDE to LONG GROUPED while maintaining individual total seed counts for each dish/replicate.
#' @details ie. An assay containing three replicates of 50 seeds each, but with significant variation in the numbers of seeds containing a viable embryo, may include the total of viable seeds per replicate.

#' @details WIDE data must be formatted as predictor variables/total seed count per dish (titled "seeds")/germination counts per time unit (titled "1", "2", "3", etc)
#' ie. | temperature | replicate | seeds | 1 | 2 | 3 |

#' @param  df A dataframe of germination count data stored in WIDE format.
#' @param x The first column to include count data.
#' @param y The final column to include count data.
#' @return A dataframe of germination count data stored in LONG GROUPED format.
#' @export


wildlong <- function(df, x, y){
  shiftup <- function(z, n){
    c(z[-(seq(n))], rep(NA, n))
  }
  df <- df %>%
    pivot_longer(cols = c(x:y),
                 names_to = "timeBef",
                 values_to = "count") %>%
    mutate ("timeAf" = timeBef) %>%
    filter(!is.na(count)) %>%
    group_by(across(1:"seeds")) %>%
    mutate ("timeAf" = shiftup(timeAf, 1)) %>%
    relocate(timeAf, .after = timeBef) %>%
    ungroup() %>%
    mutate ("timeBef" = as.numeric(
      unlist(timeBef))) %>%
    mutate ("timeAf" = as.numeric(
      unlist(timeAf))) %>%
    mutate ("timeAf" = replace_values(
      timeAf, NA ~ Inf)) %>%
    group_by(across(1:"seeds")) %>%
    mutate (NCum = cumsum(ifelse(is.na(count),
                                 0,
                                 count)) + count*0) %>%
    mutate (propCum = NCum/seeds) %>%
    ungroup() %>%
    mutate(count =ifelse
           (timeAf == "Inf",(seeds - NCum),count)) %>%
    mutate(NCum =ifelse
           (timeAf == "Inf", NA, NCum))%>%
    mutate(propCum =ifelse
           (timeAf == "Inf", NA, propCum))
}
