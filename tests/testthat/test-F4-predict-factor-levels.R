
# predict.elm() must build the model matrix with the factor levels (and contrasts) seen in training, as
# predict.lm() does through model.frame(xlev = ): the prediction of a training row equals its fitted value,
# whatever subset of rows (and so of levels) newdata holds, and a level unseen in training is an error.

f4_data <- function() {
  set.seed(1)
  data.frame(y = rnorm(60), g = rep(c("a", "b", "c"), 20), z = rnorm(60), stringsAsFactors = FALSE)
}

test_that("prediction on training rows equals the fitted values for every subset of levels (character predictor)", {
  d <- f4_data()
  mg <- elm(y ~ ., data = d, nhid = 5, actfun = "purelin")
  fv <- fitted(mg)
  levs <- c("a", "b", "c")
  # every non-empty subset of the levels: 1 level, 2 levels, all 3 levels
  for (k in seq_along(levs)) {
    for (s in utils::combn(levs, k, simplify = FALSE)) {
      idx <- which(d$g %in% s)
      expect_equal(unname(predict(mg, newdata = d[idx, c("g", "z")])), unname(fv[idx]), info = paste(s, collapse = ","))
    }
  }
  # a single row of each level (one level present, one row)
  for (i in 1:3) expect_equal(unname(predict(mg, newdata = d[i, ])), unname(fv[i]))
  # same rows given as a factor with only the levels present, or with the full levels
  idx <- which(d$g %in% c("b", "c"))
  nd <- d[idx, c("g", "z")]
  nd$g <- factor(nd$g)
  expect_equal(unname(predict(mg, newdata = nd)), unname(fv[idx]))
  nd$g <- factor(nd$g, levels = c("a", "b", "c"))
  expect_equal(unname(predict(mg, newdata = nd)), unname(fv[idx]))
})

test_that("a level unseen in training is an error naming the variable and the level", {
  d <- f4_data()
  mg <- elm(y ~ ., data = d, nhid = 5, actfun = "purelin")
  # before, "c" silently got the prediction of "b" here
  expect_error(predict(mg, newdata = data.frame(g = c("a", "c", "d"), z = 0)), "factor g has new level")
  expect_error(predict(mg, newdata = data.frame(g = "d", z = 0)), "new level.*d")
})

test_that("the model matrix in predict equals the model matrix of lm/predict.lm (reference)", {
  d <- f4_data()
  mg <- elm(y ~ ., data = d, nhid = 5, actfun = "purelin")
  lmf <- stats::lm(y ~ ., data = d)
  nd <- data.frame(g = c("c", "c", "b"), z = c(-1, 0, 2), stringsAsFactors = FALSE)
  tt <- stats::delete.response(stats::terms(lmf))
  ref_x <- stats::model.matrix(tt, stats::model.frame(tt, nd, xlev = lmf$xlevels))[, -1, drop = FALSE]
  ref <- elm_predict(unclass(mg), newdata = ref_x)
  expect_equal(unname(predict(mg, newdata = nd)), drop(unname(ref)))
  expect_equal(mg$xlevels, lmf$xlevels)
})

test_that("real data: factor predictors of warpbreaks (regression) and ToothGrowth (classification)", {
  wb <- datasets::warpbreaks
  m1 <- elm(breaks ~ wool + tension, data = wb, nhid = 6, actfun = "sig")
  for (lv in levels(wb$tension)) {
    idx <- which(wb$tension == lv)
    expect_equal(unname(predict(m1, newdata = wb[idx, ])), unname(fitted(m1)[idx]))
  }
  # one row only (a single level of both factors)
  expect_equal(unname(predict(m1, newdata = wb[30, ])), unname(fitted(m1)[30]))

  # ordered factor predictor (polynomial contrasts kept from training)
  wbo <- wb
  wbo$tension <- factor(wbo$tension, ordered = TRUE)
  m2 <- elm(breaks ~ wool + tension, data = wbo, nhid = 6, actfun = "sig")
  idx <- which(wbo$tension %in% c("M", "H"))
  expect_equal(unname(predict(m2, newdata = wbo[idx, ])), unname(fitted(m2)[idx]))

  # classification with a factor predictor (dose as a factor)
  tg <- datasets::ToothGrowth
  tg$dose <- factor(tg$dose)
  m3 <- elm(supp ~ len + dose, data = tg, nhid = 8, actfun = "sig")
  idx <- which(tg$dose == "2")
  expect_equal(unname(predict(m3, newdata = tg[idx, c("len", "dose")], type = "raw")),
               unname(fitted(m3)[idx, , drop = FALSE]))
  expect_equal(predict(m3, newdata = tg[idx, c("len", "dose")]), m3$pred_class[idx])
})

test_that("numeric-only data and a model without stored levels predict as before", {
  m <- elm(Species ~ ., data = iris, nhid = 20, actfun = "sig")
  expect_equal(predict(m, newdata = iris[1:3, -5], type = "raw"), m$predictions[1:3, ])
  expect_equal(predict(m, newdata = iris[c(1, 51, 101), -5]), m$pred_class[c(1, 51, 101)])
  # an elm object saved by an older version has no xlevels / contrasts elements
  d <- f4_data()
  mg <- elm(y ~ ., data = d, nhid = 5, actfun = "purelin")
  old <- mg
  old$xlevels <- NULL
  old$contrasts <- NULL
  expect_equal(unname(predict(old, newdata = d)), unname(fitted(mg)))
  # the response column in newdata is not needed and, if present, not used
  expect_equal(predict(mg, newdata = d[, c("g", "z")]), predict(mg, newdata = transform(d, y = NA_real_)))
})
