add_stage3_combinations <- function(results) {
  components <- c("AR(p)", "Direct AR", "Gap AR", "Fixed gap",
                  "Phillips curve", "VAR", "Local level")
  missing <- setdiff(components, results$model)
  if (length(missing) > 0L) {
    stop("Missing combination components: ", paste(missing, collapse = ", "))
  }
  stopifnot(!any(results$model %in% c("Equal weight", "Inverse RMSE")))

  forecasts <- results |> dplyr::filter(model %in% components)
  combined <- forecasts |>
    dplyr::group_by(origin, h, target, actual) |>
    dplyr::group_modify(function(current, key) {
      stopifnot(nrow(current) == length(components),
                setequal(current$model, components))
      equal_weight <- mean(current$forecast)
      past <- forecasts |>
        dplyr::filter(h == key$h, target <= key$origin) |>
        dplyr::group_by(model) |>
        dplyr::summarise(n = dplyr::n(), rmse = sqrt(mean(error^2)),
                         .groups = "drop")

      inverse_rmse <- equal_weight
      if (nrow(past) == length(components) && all(past$n >= 8L)) {
        rmse <- past$rmse[match(current$model, past$model)]
        stopifnot(all(is.finite(rmse)), all(rmse > 0))
        inverse_rmse <- stats::weighted.mean(current$forecast, 1 / rmse)
      }
      tibble::tibble(model = c("Equal weight", "Inverse RMSE"),
                     forecast = c(equal_weight, inverse_rmse))
    }) |>
    dplyr::ungroup() |>
    dplyr::mutate(error = actual - forecast) |>
    dplyr::select(model, origin, h, target, forecast, actual, error)

  dplyr::bind_rows(results, combined)
}
