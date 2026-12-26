test_that("fit_joint_model returns the expected structure", {
  withr::local_seed(1)

  study_data <- simulate_interval_censoring(
    study_cohort_size = 30,
    years_in_study = 5,
    probability_of_ever_seroconverting = 1
  )

  # cap iterations for speed; suppress the resulting "max iterations" notice
  # and dplyr's many-to-many join message (this test checks structure, not
  # convergence or messaging)
  result <- suppressWarnings(
    fit_joint_model(
      participant_level_data = study_data$pt_data,
      obs_level_data = study_data$obs_data,
      bin_width = 30,
      EM_max_iterations = 3
    )
  )

  expect_named(
    result,
    c(
      "Theta", "Mu", "Omega", "converged", "iterations",
      "convergence_metrics", "convergence_stats"
    )
  )

  # convergence_stats is built from a per-iteration log-likelihood vector:
  # one row per completed iteration, with Iteration and logL columns.
  expect_s3_class(result$convergence_stats, "data.frame")
  expect_named(result$convergence_stats, c("Iteration", "logL"))
  expect_equal(nrow(result$convergence_stats), result$iterations)
  expect_true(result$iterations >= 1)
})

test_that("check_pt_data validates censoring intervals and IDs", {
  bad_interval <- data.frame(
    ID = c(1, 2),
    L = as.Date(c("2001-05-01", "2001-02-01")),
    R = as.Date(c("2001-04-01", "2001-03-01"))
  )
  expect_error(check_pt_data(bad_interval), "L must be <= R!")

  dup_ids <- data.frame(
    ID = c(1, 1),
    L = as.Date(c("2001-01-01", "2001-02-01")),
    R = as.Date(c("2001-04-01", "2001-03-01"))
  )
  expect_error(check_pt_data(dup_ids), "duplicate IDs")
})

test_that("verbose fit_joint_model, imputation models, and plots work", {
  withr::local_seed(1)

  study_data <- simulate_interval_censoring(
    study_cohort_size = 30,
    years_in_study = 5,
    probability_of_ever_seroconverting = 1
  )

  expect_warning(
    expect_message(
      capture.output(
        joint_fit <- withCallingHandlers(
          fit_joint_model(
            participant_level_data = study_data$pt_data,
            obs_level_data = study_data$obs_data,
            bin_width = 30,
            EM_max_iterations = 2,
            verbose = TRUE
          ),
          warning = function(w) {
            if (grepl("many-to-many", conditionMessage(w))) {
              invokeRestart("muffleWarning")
            }
          }
        )
      ),
      "Starting"
    ),
    "Maximum iterations reached"
  )

  midpoint_fit <- fit_midpoint_model(
    participant_level_data = study_data$pt_data,
    obs_level_data = study_data$obs_data
  )
  expect_length(midpoint_fit, 2)

  uniform_fit <- withVisible(
    fit_uniform_model(
      participant_level_data = study_data$pt_data,
      obs_level_data = study_data$obs_data,
      n_imputations = 2
    )
  )
  expect_true(uniform_fit$visible)
  expect_length(uniform_fit$value, 2)

  cdf_plot <- withVisible(plot_CDF(1, 0.5, joint_fit$Omega))
  expect_true(cdf_plot$visible)
  expect_s3_class(cdf_plot$value, "ggplot")

  phi_plot <- withVisible(
    plot_phi_curves(
      theta_true = c(0.986, -3.88),
      theta.hat_joint = joint_fit$Theta,
      theta.hat_midpoint = midpoint_fit,
      theta.hat_uniform = uniform_fit$value
    )
  )
  expect_true(phi_plot$visible)
  expect_s3_class(phi_plot$value, "ggplot")
})
