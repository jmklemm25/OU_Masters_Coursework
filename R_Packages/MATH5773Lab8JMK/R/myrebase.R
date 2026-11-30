#' myrebase
#'
#' The purpose of this function is to rebase (or sometimes called re-level) the EPOXY data for changes in reference baseline of the factors SYSTEM and EXP-TIME.
#'
#' @param df The EPOXY data in data frame format.
#' @param SYSTEM_base The desired reference baseline for the SYSTEM factor (can be 1, 2, 3, or 4)
#' @param EXP_base The desired reference baseline for the EXP-TIME factor (can be 1, 60, or 120)
#'
#' @returns This function returns the EPOXY data in data frame format with the changed reference baselines chosen by the user.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' df <- myrebase(df = epoxy, SYSTEM_base = 2, EXP_base = 60)
#' ylm <- lm(CORRATE ~ SYSTEM + `EXP-TIME`, data = df)
#' summary(ylm)
#'
#' }
myrebase <- function(df = epoxy, SYSTEM_base, EXP_base){

  # Make sure the two variables are factors
  if (!base::is.factor(df$SYSTEM) & !base::is.factor(df$`EXP-TIME`)){

    df <- df |> dplyr::mutate(`EXP-TIME` = base::as.factor(`EXP-TIME`), SYSTEM = base::as.factor(SYSTEM))

  }

  # Do rebase
  df <- df |> dplyr::mutate(`EXP-TIME` = forcats::fct_relevel(`EXP-TIME`, base::as.character(EXP_base)), SYSTEM= forcats::fct_relevel(SYSTEM, base::as.character(SYSTEM_base)))

  # Return rebase df
  base::return(df)
}
