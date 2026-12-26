build_plot_gtable <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  ggplot2::ggplot_gtable(ggplot2::ggplot_build(p))
}

test_that("plot_funcresp() omits the 'res:' prefix on resource facets", {
  pars_res <- spec_rescomp(
    spnum = 2,
    resnum = 2,
    funcresp = funcresp_monod(
      mumax = crmatrix(0.7, 0.3, 0.4, 0.5),
      ks = crmatrix(1)
    )
  )
  p_res <- plot_funcresp(pars_res)
  expect_no_error(build_plot_gtable(p_res))
  expect_equal(
    p_res$facet$params$labeller(data.frame(res = c("Resource a", "Resource b"))),
    list(res = c("Resource a", "Resource b"))
  )

  pars_both <- spec_rescomp(
    spnum = 2,
    resnum = 2,
    funcresp = funcresp_type1(
      a = rescomp_coefs_lerp(
        crmatrix(0.12, 0.08, 0.08, 0.12),
        crmatrix(0.08, 0.12, 0.12, 0.08),
        param_name = "temp"
      )
    ),
    params = list(temp = rescomp_param_sine(period = 250))
  )
  p_both <- plot_funcresp(pars_both)
  expect_no_error(build_plot_gtable(p_both))
  expect_equal(
    p_both$facet$params$labeller(data.frame(res = c("Resource a", "Resource b"))),
    list(res = c("Resource a", "Resource b"))
  )
  expect_equal(
    p_both$facet$params$labeller(data.frame(temp = c(0, 1))),
    list(temp = c("temp: 0", "temp: 1"))
  )
})

test_that("plot_funcresp() supports custom parameter display names", {
  pars <- spec_rescomp(
    spnum = 2,
    resnum = 2,
    funcresp = funcresp_type1(
      a = rescomp_coefs_lerp(
        rescomp_coefs_lerp(
          crmatrix(0.12, 0.08, 0.08, 0.12),
          crmatrix(0.08, 0.12, 0.12, 0.08),
          param_name = "temp"
        ),
        crmatrix(0.1, 0.1, 0.1, 0.1),
        param_name = "abx"
      )
    ),
    params = list(
      temp = rescomp_param_sine(period = 250, display_name = "Temp"),
      abx = rescomp_param_square(period = 100)
    )
  )

  p_param_default <- plot_funcresp(pars)
  expect_no_error(build_plot_gtable(p_param_default))
  expect_equal(
    p_param_default$facet$params$labeller(data.frame(temp = c(0, 1), abx = c(0, 1))),
    list(temp = c("Temp: 0", "Temp: 1"), abx = c("abx: 0", "abx: 1"))
  )

  p_override_vec <- plot_funcresp(
    pars,
    display_names = c(temp = "Temperature (C)", abx = "Antibiotic concentration")
  )
  expect_no_error(build_plot_gtable(p_override_vec))
  expect_equal(
    p_override_vec$facet$params$labeller(data.frame(temp = c(0, 1), abx = c(0, 1))),
    list(
      temp = c("Temperature (C): 0", "Temperature (C): 1"),
      abx = c("Antibiotic concentration: 0", "Antibiotic concentration: 1")
    )
  )

  p_override_list <- plot_funcresp(
    pars,
    display_names = list(abx = "Antibiotic"),
    madj = TRUE
  )
  expect_no_error(build_plot_gtable(p_override_list))
  expect_equal(
    p_override_list$facet$params$labeller(data.frame(temp = c(0, 1), abx = c(0, 1))),
    list(temp = c("Temp: 0", "Temp: 1"), abx = c("Antibiotic: 0", "Antibiotic: 1"))
  )
})

test_that("rescomp_param_*() store display_name across constructors", {
  p_custom <- rescomp_param_custom(function(t) t, display_values = c(0, 1), display_name = "Custom")
  p_tri <- rescomp_param_triangle(display_name = "Triangle")
  p_sq <- rescomp_param_square(display_name = "Square")

  pars <- spec_rescomp(
    spnum = 1,
    resnum = 1,
    params = list(c = p_custom, t = p_tri, s = p_sq)
  )
  p <- plot_funcresp(pars)
  expect_no_error(build_plot_gtable(p))
  expect_equal(
    p$facet$params$labeller(data.frame(c = 0, t = 0, s = 0)),
    list(c = "Custom: 0", t = "Triangle: 0", s = "Square: 0")
  )
})

test_that("plot_funcresp() validates display_names", {
  pars <- spec_rescomp(
    params = list(temp = rescomp_param_sine(period = 250))
  )

  expect_error(plot_funcresp(pars, display_names = "Temperature"))
  expect_error(plot_funcresp(pars, display_names = list(temp = "Temperature", "Unnamed")))
  expect_error(plot_funcresp(pars, display_names = c(unknown = "Unknown")))
  expect_error(plot_funcresp(pars, display_names = list(temp = 123)))
  expect_error(plot_funcresp(pars, display_names = list(temp = c("A", "B"))))
  expect_error(plot_funcresp(pars, display_names = c(temp = NA_character_)))
  expect_error(plot_funcresp(pars, display_names = list(temp = NULL)))

  pars_no_params <- spec_rescomp()
  expect_no_error(build_plot_gtable(plot_funcresp(pars_no_params)))
  expect_error(plot_funcresp(pars_no_params, display_names = c(temp = "Temperature")))
})
