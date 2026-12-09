# Robustness of the state-level estimates: each row changes one choice of the main specification

source(here::here("code", "project", "functions.R"))

d = read.csv(here("data", "clean", "state_panel_analysis.csv"), colClasses = c(state = "character", unit = "character"))
main = d[d$t >= first_q, ]
specs = list(
  list(label = "Main specification", data = main),
  list(label = "No seasonal adjustment", data = main, raw = TRUE),
  list(label = "Unweighted states", data = main, w = NULL),
  list(label = "22 states with no minimum wage increase", data = main[main$unit %in% c(ca, non_increasers), ]),
  list(label = "Base quarter 2024Q1", data = main, base = 2024),
  list(label = "Adds 2019 (2020 and 2021 left out)", data = d[d$t < 2020 | d$t >= first_q, ]),
  list(label = "California pre-trend projected", data = main, trend = TRUE),
  list(label = "Placebo law in 2022Q4 (data to 2023Q3)", data = main[main$t <= base_q, ],
       base = 2022.5, start = 2022.75))
outcomes = c(emp_ff = "Fast-food employment", gap = "Triple difference", wage_ff = "Fast-food weekly wage")

tab5 = do.call(rbind, lapply(specs, function(s) {
  do.call(rbind, lapply(names(outcomes), function(v) {
    y = if (isTRUE(s$raw)) paste0(v, "_raw") else v
    w = if ("w" %in% names(s)) s$w else "w"
    r = placebo_did(s$data, y, ca, w, base = if (is.null(s$base)) base_q else s$base,
                    start = if (is.null(s$start)) start_q else s$start, trend = isTRUE(s$trend))
    data.frame(spec = s$label, outcome = outcomes[[v]], post = r$est$post, p_perm = r$p,
               p_perm_std = r$p_std, n_states = length(unique(s$data$unit)))
  }))
}))
save_table(tab5, "table5_robustness")
cat("Table 5. Robustness, California minus comparison states (log points x 100)\n")
w5 = reshape(tab5[, c("spec", "outcome", "post", "p_perm")], idvar = "spec", timevar = "outcome", direction = "wide")
print(w5, digits = 3, row.names = FALSE)
