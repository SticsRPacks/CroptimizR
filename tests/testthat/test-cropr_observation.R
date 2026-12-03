context("Observation lists with the cropr_observation class")

# Each function handling observations is run on the same data given as a plain
# list and as a cropr_observation list: results must be the same.

obs_list <- list(
  sit1 = data.frame(
    Date = as.POSIXct(c("2009-11-30", "2009-12-10")),
    var1 = c(1.1, 1.5), var2 = c(NA, 2.1)
  ),
  sit2 = data.frame(
    Date = as.POSIXct(c("2009-11-30", "2009-12-05")),
    var1 = c(1.3, 2)
  ),
  sit3 = data.frame(
    Date = as.POSIXct(c("2010-10-03", "2010-10-04")),
    var1 = c(1., 1.1), var2 = c(2.0, 2.1)
  )
)
obs_cropr <- as_cropr_obs(obs_list)

sim_list <- lapply(obs_list, function(x) {
  x[, -1] <- x[, -1] * 1.1 + 0.2
  x$var2 <- 1
  x
})
attr(sim_list, "class") <- "cropr_simulation"

test_that("is.obs accepts cropr_observation lists", {
  expect_true(CroptimizR:::is.obs(obs_cropr))
})

test_that("filter_obs gives the same results and keeps the class", {
  cases <- list(
    list(var = "var1", include = TRUE),
    list(var = "var2", include = TRUE),
    list(var = "var1"),
    list(situation = c("sit1", "sit3"), include = TRUE),
    list(situation = "sit2"),
    list(dates = as.POSIXct("2009-11-30"), include = TRUE),
    list(dates = as.POSIXct("2009-11-30")),
    list(var = "var2", situation = c("sit1", "sit2"), include = TRUE)
  )
  for (args in cases) {
    res_plain <- suppressWarnings(do.call(filter_obs, c(list(obs_list), args)))
    res_cropr <- suppressWarnings(do.call(filter_obs, c(list(obs_cropr), args)))
    expect_s3_class(res_cropr, "cropr_observation")
    expect_equal(unclass(res_cropr), res_plain)
  }
})

test_that("intersect_sim_obs gives the same results", {
  res_plain <- CroptimizR:::intersect_sim_obs(sim_list, obs_list)
  res_cropr <- CroptimizR:::intersect_sim_obs(sim_list, obs_cropr)
  expect_equal(unclass(res_cropr$obs_list), unclass(res_plain$obs_list))
  expect_equal(res_cropr$sim_list, res_plain$sim_list)
})

test_that("make_obsSim_consistent and check_obsSim_consistency work", {
  res_plain <- CroptimizR:::make_obsSim_consistent(sim_list, obs_list)
  res_cropr <- CroptimizR:::make_obsSim_consistent(sim_list, obs_cropr)
  expect_equal(unclass(res_cropr$obs_list), res_plain$obs_list)
  expect_equal(res_cropr$sim_list, res_plain$sim_list)
  expect_no_error(CroptimizR:::check_obsSim_consistency(sim_list, obs_cropr))
})

test_that("is_sim_inf_or_na gives the same results", {
  inter <- CroptimizR:::intersect_sim_obs(sim_list, obs_list)
  expect_equal(
    CroptimizR:::is_sim_inf_or_na(
      inter$sim_list, as_cropr_obs(inter$obs_list), c(p = 1)
    ),
    CroptimizR:::is_sim_inf_or_na(inter$sim_list, inter$obs_list, c(p = 1))
  )
})

test_that("criteria and likelihoods give the same values", {
  inter <- CroptimizR:::intersect_sim_obs(sim_list, obs_list)
  sim <- inter$sim_list
  obs_plain <- inter$obs_list
  obs_cr <- as_cropr_obs(obs_plain)
  for (crit in list(
    crit_ols, crit_log_cwss, crit_log_cwss_corr,
    likelihood_log_ciidn, likelihood_log_ciidn_corr
  )) {
    expect_equal(crit(sim, obs_cr), crit(sim, obs_plain))
  }
  weight <- function(obs, ...) abs(obs) + 1
  expect_equal(
    crit_wls(sim, obs_cr, weight),
    crit_wls(sim, obs_plain, weight)
  )
})

test_that("information criteria give the same values", {
  for (ic in list(AIC, AICc, BIC)) {
    expect_equal(
      ic(obs_cropr, crit_value = 5, param_nb = 2),
      ic(obs_list, crit_value = 5, param_nb = 2)
    )
  }
})
