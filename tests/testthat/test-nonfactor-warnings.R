test_that("testInteractions warns informatively for numeric variables in lm", {
	set.seed(1)
	df <- data.frame(
		y = rnorm(20),
		x = seq_len(20),
		f = factor(rep(c("a", "b"), 10))
	)
	mod_num <- lm(y ~ x, data = df)
	mod_mix <- lm(y ~ x * f, data = df)

	expect_warning(
		res1 <- testInteractions(mod_num, pairwise = "x"),
		regexp = "not factors.*x"
	)
	expect_identical(rownames(res1)[1L], "Mean")

	expect_warning(
		res2 <- testInteractions(mod_mix, pairwise = "x", fixed = "f"),
		regexp = "not factors.*x"
	)
	expect_identical(rownames(res2)[1:2], c("a", "b"))

	expect_warning(
		res3 <- testInteractions(mod_mix, residual = "x"),
		regexp = "not factors.*x"
	)
	expect_identical(rownames(res3)[1L], "Mean")

	expect_warning(
		testInteractions(mod_mix, across = "x"),
		regexp = "not factors.*x"
	)

	expect_warning(
		testInteractions(mod_mix, custom = list(x = c(1, -1))),
		regexp = "not factors.*x"
	)
})

test_that("testInteractions distinguishes non-factor model variables from missing variables", {
	set.seed(2)
	df <- data.frame(
		y = rnorm(20),
		x = seq_len(20),
		f = factor(rep(c("a", "b"), 10))
	)
	mod <- lm(y ~ x * f, data = df)

	expect_warning(
		testInteractions(mod, pairwise = "z"),
		regexp = "not in the model.*z"
	)

	warnings_seen <- character()
	withCallingHandlers(
		testInteractions(mod, pairwise = c("x", "z")),
		warning = function(w) {
			warnings_seen <<- c(warnings_seen, conditionMessage(w))
			invokeRestart("muffleWarning")
		}
	)
	expect_length(warnings_seen, 2L)
	expect_match(warnings_seen[1L], "not factors.*x")
	expect_match(warnings_seen[2L], "not in the model.*z")
})

test_that("interactionMeans warns informatively for numeric and missing variables", {
	set.seed(3)
	df <- data.frame(
		y = rnorm(20),
		x = seq_len(20),
		f = factor(rep(c("a", "b"), 10))
	)
	mod_num <- lm(y ~ x, data = df)
	mod_mix <- lm(y ~ x * f, data = df)

	expect_warning(
		im1 <- interactionMeans(mod_num, factors = "x"),
		regexp = "not factors.*x"
	)
	expect_s3_class(im1, "interactionMeans")
	expect_equal(nrow(im1), 1L)

	expect_warning(
		im2 <- interactionMeans(mod_mix, factors = c("x", "f")),
		regexp = "not factors.*x"
	)
	expect_equal(nrow(im2), 2L)
	expect_identical(attr(im2, "factors"), "f")

	expect_warning(
		im3 <- interactionMeans(mod_mix, factors = "z"),
		regexp = "not in the model.*z"
	)
	expect_equal(nrow(im3), 1L)
})

test_that("valid factor and slope specifications emit no warnings across model types", {
	set.seed(4)
	df <- data.frame(
		y = rnorm(20),
		y2 = rnorm(20),
		x = seq_len(20),
		f = factor(rep(c("a", "b"), 10)),
		g = factor(rep(1:4, each = 5))
	)
	mod_lm <- lm(y ~ x * f, data = df)
	expect_no_warning(testInteractions(mod_lm, pairwise = "f", slope = "x"))
	expect_no_warning(interactionMeans(mod_lm, factors = list("f"), slope = "x"))

	mod_glm <- glm(round(abs(y) * 10) ~ x * f, data = df, family = poisson())
	expect_warning(
		testInteractions(mod_glm, pairwise = "x"),
		regexp = "not factors.*x"
	)

	mod_mlm <- lm(cbind(y, y2) ~ x * f, data = df)
	idata <- data.frame(time = factor(c("t1", "t2")))
	expect_no_warning(testInteractions(mod_mlm, pairwise = c("f", "time"), idata = idata))
	expect_warning(
		testInteractions(mod_mlm, pairwise = "x", idata = idata),
		regexp = "not factors.*x"
	)

	idata_num <- data.frame(time = factor(c("t1", "t2")), num = c(1, 2))
	idata_warn <- NULL
	tryCatch(
		withCallingHandlers(
			testInteractions(mod_mlm, pairwise = "num", idata = idata_num),
			warning = function(w) {
				idata_warn <<- conditionMessage(w)
				invokeRestart("muffleWarning")
			}
		),
		error = function(e) NULL
	)
	expect_match(idata_warn, "idata.*not factors.*num")
	expect_false(grepl("slope", idata_warn))

	if (requireNamespace("nlme", quietly = TRUE)) {
		mod_lme <- nlme::lme(y ~ x * f, random = ~1 | g, data = df)
		expect_warning(
			testInteractions(mod_lme, pairwise = "x"),
			regexp = "not factors.*x"
		)
	}

	if (requireNamespace("lme4", quietly = TRUE)) {
		mod_lmer <- lme4::lmer(y ~ x * f + (1 | g), data = df)
		expect_warning(
			testInteractions(mod_lmer, pairwise = "x"),
			regexp = "not factors.*x"
		)
	}
})
