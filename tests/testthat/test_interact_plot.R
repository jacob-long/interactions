context("interact_plot lm")

states <- as.data.frame(state.x77)
states$HSGrad <- states$`HS Grad`
states$o70 <- 0
states$o70[states$`Life Exp` > 70] <- 1
states$o70n <- states$o70
states$o70 <- factor(states$o70)
states$o70l <- states$`Life Exp` > 70
states$o70c <- ifelse(states$o70l, yes = "yes", no = "no")
set.seed(3)
states$wts <- runif(50, 0, 3)
fit <- lm(Income ~ HSGrad*Murder*Illiteracy + o70 + Area, data = states)
fit2 <- lm(Income ~ HSGrad*o70, data = states)
fit2n <- lm(Income ~ HSGrad*o70n, data = states)
fitw <- lm(Income ~ HSGrad*Murder*Illiteracy + o70 + Area, data = states,
           weights = wts)
fitl <- lm(Income ~ HSGrad*o70l, data = states)
fitc <- lm(Income ~ HSGrad*Murder + o70c, data = states)

library(vdiffr)
# Sys.setenv("VDIFFR_RUN_TESTS" = FALSE)

if (requireNamespace("survey")) {
  suppressMessages(library(survey, quietly = TRUE))
  data(api)
  dstrat <- svydesign(id = ~1, strata = ~stype, weights = ~pw, data = apistrat,
                      fpc = ~fpc)
  regmodel <- svyglm(api00 ~ ell * meals * both + sch.wide, design = dstrat)
}

test_that("interact_plot works for lm", {
  plma <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                        mod2 = HSGrad, centered = "all")
  expect_doppelganger("plma", plma)
  expect_warning(
    plmm <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                          mod2 = HSGrad, centered = "HSGrad")
  )
  expect_doppelganger("plmm", plmm)
  plm1 <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                        mod2 = HSGrad, centered = "Area")
  expect_doppelganger("plm1", plm1)
  plm0 <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                        mod2 = HSGrad, centered = "none")
  expect_doppelganger("plm0", plm0)
})

test_that("interact_plot: robust standard errors work", {
  plmrob <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                        mod2 = HSGrad, centered = "all", robust = TRUE)
  expect_doppelganger("plmrob", plmrob)
})

test_that("interact_plot interval width changes ribbons", {
  fit_int <- lm(mpg ~ cyl * hp, data = mtcars)
  p95 <- interact_plot(fit_int, pred = cyl, modx = hp, interval = TRUE,
                       int.width = .95)
  p40 <- interact_plot(fit_int, pred = cyl, modx = hp, interval = TRUE,
                       int.width = .4)

  ribbon_width <- function(p) {
    layers <- ggplot2::ggplot_build(p)$data
    ribbon <- layers[vapply(layers, function(x) {
      all(c("ymin", "ymax") %in% names(x))
    }, logical(1))][[1]]
    max(ribbon$ymax - ribbon$ymin)
  }

  expect_lt(ribbon_width(p40), ribbon_width(p95))
})

test_that("interact_plot intervals do not add NA linetype legend levels", {
  fit_int <- lm(mpg ~ cyl * hp, data = mtcars)
  p <- interact_plot(fit_int, pred = cyl, modx = hp, interval = TRUE)
  built <- ggplot2::ggplot_build(p)
  linetype_scale <- built$plot$scales$get_scales("linetype")
  linetypes <- linetype_scale$get_limits()

  expect_false(any(is.na(linetypes)))
})

test_that("interact_plot point.shape works with continuous moderators", {
  fit_int <- lm(mpg ~ hp * wt, data = mtcars)
  p <- interact_plot(fit_int, pred = hp, modx = wt, plot.points = TRUE,
                     point.shape = TRUE)
  layers <- ggplot2::ggplot_build(p)$data
  points <- layers[vapply(layers, function(x) {
    all(c("shape", "stroke") %in% names(x))
  }, logical(1))][[1]]

  expect_gt(length(unique(points$shape)), 1)
})

test_that("interact_plot point.shape accepts another discrete variable", {
  d <- mtcars
  d$gear_f <- factor(d$gear)
  fit_int <- lm(mpg ~ hp * wt + gear_f, data = d)
  p <- interact_plot(fit_int, pred = hp, modx = wt, plot.points = TRUE,
                     partial.residuals = TRUE, point.shape = gear_f)
  layers <- ggplot2::ggplot_build(p)$data
  points <- layers[vapply(layers, function(x) {
    all(c("shape", "stroke") %in% names(x))
  }, logical(1))][[1]]

  expect_equal(length(unique(points$shape)), nlevels(d$gear_f))
})

test_that("rug plots work", {
  plmrugb <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                     mod2 = HSGrad, centered = "all", rug = TRUE)
  expect_doppelganger("plmrugb", plmrugb)

  plmruglb <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                            mod2 = HSGrad, centered = "all", rug = TRUE,
                            rug.sides = "lb")
  expect_doppelganger("plmruglb", plmruglb)
})


test_that("interact_plot works for weighted lm", {
  plmw <- interact_plot(model = fitw, pred = Murder, modx = Illiteracy,
                        mod2 = HSGrad, modx.values = c(1, 1.5, 2),
                        centered = "all")
  expect_doppelganger("plmw", plmw)
})

test_that("interact_plot works for lm w/ logical", {
  plmtf <- interact_plot(model = fitl, pred = HSGrad, modx = o70l)
  expect_doppelganger("plmtf", plmtf)
})

test_that("interact_plot works for lm w/ non-focal character", {
  plmnfchar <- interact_plot(model = fitc, pred = HSGrad, modx = Murder)
  expect_doppelganger("plmnfchar", plmnfchar)
})

test_that("interact_plot accepts user-specified values and labels", {
  plmlabelsc <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                              mod2 = HSGrad, centered = "all",
                              modxvals = c(1.5, 2, 2.5),
                              modx.labels = c("None","Low","High"),
                              mod2vals = c(58, 60, 62),
                              mod2.labels = c("Low","Average","High"))
  expect_doppelganger("plmlabelsc", plmlabelsc)

  # Alternate input
  plmlabelsc2 <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                              mod2 = HSGrad, centered = "all",
                              modxvals = c("None" = 1.5, "Low" = 2,
                                           "High" = 2.5),
                              mod2vals = c("Low" = 58, "Average" = 60,
                                           "High" = 62))
  expect_doppelganger("plmlabelsc2", plmlabelsc2)

  # ~~Reject~~ Accept logical/factor pred
  expect_doppelganger("plmlabelscpred interact_plot to cat_plot",
                      interact_plot(model = fit2, pred = o70, modx = HSGrad,
                                    pred.labels = c("Under","Over")))
  plmlabelscpred <- interact_plot(model = fit2n, pred = o70n, modx = HSGrad,
                                  pred.labels = c("Under","Over"))
  expect_doppelganger("plmlabelscpred", plmlabelscpred)

  # Sort properly
  plmlabelscs <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                              mod2 = HSGrad, centered = "all",
                              modxvals = c(2.5, 2, 1.5),
                              modx.labels = c("High","Low","None"),
                              mod2vals = c(62, 60, 58),
                              mod2.labels = c("High","Average","Low"))
  expect_doppelganger("plmlabelscs", plmlabelscs)
})

test_that("interact_plot terciles modxval/mod2val works", {
  expect_message(
    plmtercs <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                              mod2 = HSGrad, modxvals = "terciles",
                              mod2vals = "terciles", centered = "none")
  )
  expect_doppelganger("plmtercs", plmtercs)
})

test_that("interact_plot linearity.check works", {
  plmlinearchp <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                                modxvals = "terciles", linearity.check = TRUE,
                                plot.points = TRUE, jitter = 0)
  expect_doppelganger("plmlinearchp", plmlinearchp)
  plmlinearchnp <- interact_plot(model = fit, pred = Murder, modx = Illiteracy,
                                 modxvals = "terciles", linearity.check = TRUE)
  expect_doppelganger("plmlinearchnp", plmlinearchnp)
})

context("interact_plot svyglm")

test_that("interact_plot works for svyglm", {
  skip_if_not_installed("survey")
  psvya <- interact_plot(regmodel, pred = ell, modx = meals,  mod2 = both,
                         centered = "all")
  expect_doppelganger("psvya", psvya)
  expect_warning(
    psvy1 <- interact_plot(regmodel, pred = ell, modx = meals, mod2 = both,
                           centered = "ell")
  )
  expect_doppelganger("psvy1", psvy1)
})

test_that("interact_plot and cat_plot work for svrepglm with factor covariates", {
  skip_if_not_installed("survey")
  data(api)
  api_dat <- apiclus2
  api_dat$comp_c <- as.character(api_dat$comp.imp)
  api_dat$yr_o <- ordered(api_dat$yr.rnd)
  api_dat$stype_unused <- factor(api_dat$stype,
                                 levels = c("E", "H", "M", "UNUSED"))
  contrasts(api_dat$stype) <- contr.sum(3)

  dclus2 <- svydesign(id = ~dnum + snum, weights = ~pw, data = api_dat)
  rclus2 <- as.svrepdesign(dclus2)

  fit_des <- svyglm(snum ~ stype * sch.wide * api99 + comp.imp,
                    family = gaussian, design = dclus2)
  fit_rep <- svyglm(snum ~ stype * sch.wide * api99 + comp.imp,
                    family = gaussian, design = rclus2)

  p_des <- interact_plot(fit_des, pred = api99, modx = stype, mod2 = sch.wide)
  p_rep <- interact_plot(fit_rep, pred = api99, modx = stype, mod2 = sch.wide)
  expect_s3_class(p_rep, "ggplot")
  expect_equal(p_rep$data$snum, p_des$data$snum)

  p_null_nd <- interact_plot(fit_rep, pred = api99, modx = stype,
                             mod2 = sch.wide, new_data = NULL)
  expect_equal(p_null_nd$data$snum, p_des$data$snum)

  p_sub_des <- interact_plot(fit_des, pred = api99, modx = stype,
                             modx.values = c("E", "H"), mod2 = sch.wide,
                             interval = TRUE)
  p_sub <- interact_plot(fit_rep, pred = api99, modx = stype,
                         modx.values = c("E", "H"), mod2 = sch.wide,
                         interval = TRUE)
  expect_s3_class(p_sub, "ggplot")
  expect_equal(p_sub$data$snum, p_sub_des$data$snum)

  p_cat_des <- cat_plot(fit_des, pred = stype, modx = sch.wide,
                        pred.values = c("E", "H"))
  p_cat <- cat_plot(fit_rep, pred = stype, modx = sch.wide,
                    pred.values = c("E", "H"))
  expect_s3_class(p_cat, "ggplot")
  expect_equal(p_cat$data$snum, p_cat_des$data$snum)

  fit_cov_des <- svyglm(snum ~ stype * sch.wide * api99 + comp_c + yr_o,
                        family = gaussian, design = dclus2)
  fit_cov_rep <- svyglm(snum ~ stype * sch.wide * api99 + comp_c + yr_o,
                        family = gaussian, design = rclus2)
  p_cov_des <- interact_plot(fit_cov_des, pred = api99, modx = stype,
                             mod2 = sch.wide)
  p_cov_rep <- interact_plot(fit_cov_rep, pred = api99, modx = stype,
                             mod2 = sch.wide)
  expect_equal(p_cov_rep$data$snum, p_cov_des$data$snum)

  fit_nchar_des <- svyglm(snum ~ stype * sch.wide * api99 + I(nchar(comp_c)),
                          family = gaussian, design = dclus2)
  fit_nchar_rep <- svyglm(snum ~ stype * sch.wide * api99 + I(nchar(comp_c)),
                          family = gaussian, design = rclus2)
  p_nchar_des <- interact_plot(fit_nchar_des, pred = api99, modx = stype,
                               mod2 = sch.wide)
  p_nchar_rep <- interact_plot(fit_nchar_rep, pred = api99, modx = stype,
                               mod2 = sch.wide)
  expect_equal(p_nchar_rep$data$snum, p_nchar_des$data$snum)

  fit_inl_des <- svyglm(snum ~ stype * sch.wide * api99 +
                          factor(comp_c) + ordered(yr.rnd),
                        family = gaussian, design = dclus2)
  fit_inl_rep <- svyglm(snum ~ stype * sch.wide * api99 +
                          factor(comp_c) + ordered(yr.rnd),
                        family = gaussian, design = rclus2)
  p_inl_des <- interact_plot(fit_inl_des, pred = api99, modx = stype,
                             mod2 = sch.wide)
  p_inl_rep <- interact_plot(fit_inl_rep, pred = api99, modx = stype,
                             mod2 = sch.wide)
  expect_equal(p_inl_rep$data$snum, p_inl_des$data$snum)

  fit_unused <- svyglm(snum ~ stype_unused * sch.wide * api99,
                       family = gaussian, design = rclus2)
  expect_error(
    interact_plot(fit_unused, pred = api99, modx = stype_unused,
                  modx.values = c("E", "UNUSED"), mod2 = sch.wide),
    "has new levels? UNUSED"
  )

  fit_bin_des <- svyglm(sch.wide ~ stype * api99 + comp.imp,
                        family = quasibinomial(), design = dclus2)
  fit_bin_rep <- svyglm(sch.wide ~ stype * api99 + comp.imp,
                        family = quasibinomial(), design = rclus2)
  p_bin_des <- interact_plot(fit_bin_des, pred = api99, modx = stype,
                             interval = TRUE, outcome.scale = "response")
  p_bin_rep <- interact_plot(fit_bin_rep, pred = api99, modx = stype,
                             interval = TRUE, outcome.scale = "response")
  expect_equal(p_bin_rep$data$sch.wide, p_bin_des$data$sch.wide)

  p_link_des <- interact_plot(fit_bin_des, pred = api99, modx = stype,
                              interval = TRUE, outcome.scale = "link")
  p_link_rep <- interact_plot(fit_bin_rep, pred = api99, modx = stype,
                              interval = TRUE, outcome.scale = "link")
  expect_equal(p_link_rep$data$sch.wide, p_link_des$data$sch.wide)
})

context("interact_plot merMod")

test_that("interact_plot works for lme4", {
  skip_if_not_installed("lme4")
  library(lme4, quietly = TRUE)
  data(VerbAgg)
  VerbAgg$mode_numeric <- as.numeric(VerbAgg$mode)
  mve <- lmer(Anger ~ Gender * mode + btype +  (1 | item), data = VerbAgg)
  mv <- lmer(Anger ~ Gender * mode_numeric + btype +  (1 | item),
             data = VerbAgg)
  gm <- glmer(incidence ~ period + (1 | herd), family = poisson, data = cbpp,
              offset = log(size))
  
  expect_doppelganger("plme4 interact_plot to cat_plot",
                      interact_plot(mve, pred = mode, modx = Gender))
  plme4 <- interact_plot(mv, pred = mode_numeric, modx = Gender)
  expect_doppelganger("plme4", plme4)
  # expect_message(
    plme4i <- interact_plot(mv, pred = mode_numeric, modx = Gender,
                            interval = TRUE)
  # )
  expect_doppelganger("plme4i", plme4i)
})
context("interact_plot offsets")

set.seed(100)
exposures <- rpois(50, 50)
counts <- exposures - rpois(50, 25)
money <- (counts/exposures) + rnorm(50, sd = 1)
talent <- counts*.5 + rnorm(50, sd = 3)
poisdat <- as.data.frame(cbind(exposures, counts, talent, money))
pmod <- glm(counts ~ talent*money, offset = log(exposures), data = poisdat,
            family = poisson)

test_that("interact_plot handles offsets", {
  expect_message(
    pglmoff <- interact_plot(pmod, pred = talent, modx = money)
  )
  expect_doppelganger("pglmoff", pglmoff)
})

test_that("interact_plot handles offsets with robust SE", {
  expect_message(
    pglmrob <- interact_plot(pmod, pred = talent, modx = money, robust = TRUE)
  )
  expect_doppelganger("pglmrob", pglmrob)
})

test_that("sim_slopes handles offsets", {
  expect_s3_class(sim_slopes(pmod, pred = talent, modx = money), "sim_slopes")
})

### Code used to create brmsfit and stanreg test objects
# library(brms)
# fit1 <- brm(count ~ log_Age_c + log_Base4_c * Trt
#                    + (1 | patient) + (1 | obs),
#                  data = epilepsy, family = poisson(),
#                  prior = c(prior(student_t(5,0,10), class = b),
#                            prior(cauchy(0,2), class = sd)),
#                  cores = 2, chains = 2, iter = 2000)
# saveRDS(fit1, "brmfit.rds")
#
# library(rstanarm)
# fitrs <- stan_glmer(incidence ~ size * as.numeric(period) + (1 | herd),
#                   data = lme4::cbpp, family = poisson,
#                   # this next line is only to keep the example small in size!
#                   chains = 2, cores = 2, seed = 12345, iter = 500)
# saveRDS(fitrs, "rsafit.rds")

#### brms and rstanarm tests #################################################

context("brmsfit plots 2")
test_that("brmsfit objects are supported", {
  skip_if_not_installed("brms")
  
  bfit <- readRDS("brmfit.rds")
  pbfcat <- cat_plot(bfit, pred = "Trt", interval = TRUE)
  expect_doppelganger("pbfcat", pbfcat)
  pbfcont <- interact_plot(bfit, pred = "log_Base4_c", modx = "Trt",
                           interval = TRUE)
  expect_doppelganger("pbfcont", pbfcont)
})

context("stanreg plots")

test_that("stanreg objects are supported", {
  rsfit <- readRDS("rsafit.rds")
  library(lme4)
  data(cbpp)
  skip_if_not_installed("lme4")
  skip_if_not_installed("rstanarm")
  prsacont <- interact_plot(rsfit, pred = "size", modx = "period",
                            interval = TRUE, data = cbpp)
  expect_doppelganger("prsacont", prsacont)
})
