#' Ordinary Linear Regression leave-one-out cross validation
#'
#' @description A linear regression LOOCV
#'
#' @param data data.frame the table working on
#' @param response str, the name of column of target variable in table data
#' @param predictor vector of str, the list of all variables used as exogenous variables in the table data
#'
#' @return a list of three terms, "loocv_rmse" is the root of mean square deviation, "response_sd" is the standard deviation of response variable, "r2_cv" is the R-square of cross validation as a one value criteria
#'
#' @export
OLS_loocv_test = function(data, response, predictor){
  drop_na_data = data %>%
    dplyr::select(tidyr::all_of(c(response, predictor))) %>%
    tidyr::drop_na()
  # Fit linear regression using glm() instead of lm()
  # (family = gaussian is identical to lm)
  fit = stats::glm(
    stats::reformulate(
      c(predictor),
      response = response,
      intercept = TRUE),
    data = drop_na_data,
    family = stats::gaussian(link = "identity")
    )
  # Run leave-one-out cross-validation (LOOCV)
  cv_res = boot::cv.glm(drop_na_data, fit)
  # Extract LOOCV raw Mean Squared Error (MSE) and Root Mean Squared Error (RMSE)
  loocv_rmse = base::sqrt(cv_res$delta[1])
  response_sd = drop_na_data %>%
    dplyr::pull(response) %>%
    stats::sd()
  return(list(
    "loocv_rmse" = loocv_rmse,
    "response_sd" = response_sd,
    "r2_cv" = 1-(loocv_rmse/response_sd)^2
  ))
}

#' Ordinary Linear Regression leave-one-out cross validation wrapper
#'
#' @description A wrapper running multiple linear regression LOOCV and return a tidied output
#'
#' @param data data.frame the table working on
#' @param response str, the name of column of target variable in table data
#' @param variable_of_interest vector of str, the list of variables as exogenous variables in the table data, will be looped one at a time
#' @param adjustments vector of str, the list of variables as adjustment variables in the table data, will be used for all predictor of interest
#'
#' @return data.frame with three columns "loocv_rmse", "response_sd", "r2_cv"
#'
#' @export
OLS_loocv_wrapper = function(data, response, variable_of_interest, adjustments) {
  results = base::lapply(variable_of_interest, function(predictor) {
    OLS_loocv_test(
      response = response,
      predictor = c(predictor, adjustments),
      data = data
    )
  })
  results = dplyr::bind_rows(results)
  results = dplyr::mutate(
    results,
    predictor = variable_of_interest,
    .before = 1
  ) %>%
    tibble::column_to_rownames(var = "predictor")
  return(results)
}
