test_that("checklist notation becomes readable HTML, and code names stay code", {
  h <- as.character(pretty_math("U_{i,\\psi} = T_{C_i} + e^{\\psi} T_{E_i}, with e^{-\\psi} the ratio"))
  expect_match(h, "U<sub>i,ψ</sub>", fixed = TRUE)
  expect_match(h, "T<sub>C<sub>i</sub></sub>", fixed = TRUE)
  expect_match(h, "e<sup>ψ</sup>", fixed = TRUE)
  expect_match(h, "e<sup>-ψ</sup>", fixed = TRUE)
  h2 <- as.character(pretty_math("Inspect p_z and p_kmstar from plot(object) < 5"))
  expect_match(h2, "<code>p_z</code>", fixed = TRUE)
  expect_match(h2, "<code>plot(object)</code>", fixed = TRUE)
  expect_match(h2, "&lt; 5", fixed = TRUE)
  expect_false(grepl("<sub>z", h2, fixed = TRUE))
})

cases <- list(c("immdef", "rpsftm"), c("immdef", "ipe"), c("sim_subject", "tsesimp"), c("sim_panel", "tsegest"),
              c("sim_panel", "ipcw"), c("sim_panel", "msm"), c("shilong", "tsesimp"))
for (cs in cases) local({
  key <- cs[1]; m <- cs[2]
  test_that(sprintf("formatted summary for %s / %s shows every item and its tables", key, m), {
    fit <- run_preset(key, m, list(n_boot = 100, seed = 1))$run$fit
    s <- summary(fit)
    html <- as.character(summary_ui(fit))
    for (id in s$reporting[[1]]) expect_match(html, sprintf(">%s</span>", id), fixed = TRUE)
    expect_match(html, "<table", fixed = TRUE)
    expect_match(html, "Analysis population", fixed = TRUE)
    expect_match(html, "Bootstrap performance", fixed = TRUE)
    expect_false(grepl("Call:", html, fixed = TRUE))
    # every printed section header appears, formatted or as text
    blocks <- summary_blocks(utils::capture.output(print(s)), s$reporting[[1]])
    for (b in Filter(function(b) b$type == "section", blocks)) expect_match(html, b$title, fixed = TRUE)
  })
})

test_that("an unknown section falls back to its printed text", {
  lines <- c("Title", "", "Something new", " a  b", " 1  2", "", "X1: first item")
  b <- summary_blocks(lines, "X1")
  expect_identical(b[[1]]$title, "Something new")
  expect_identical(b[[1]]$text, c(" a  b", " 1  2"))
  expect_identical(b[[2]], list(type = "item", id = "X1"))
})

test_that("missing-predictor tables label the count columns as trtswitch's print does", {
  # on the row "Included in model", `missing` and `missing_pct` hold the number and percent included
  tab <- data.frame(trtrand = 0, model = "Denominator",
                    predictor = c("cattdc", "Any covariates missing", "Included in model"),
                    missing = c(118, 118, 2027), total = 2145, missing_pct = c(5.5, 5.5, 94.5))
  h <- as.character(html_table(tab))
  expect_match(h, ">Observations, n</span>", fixed = TRUE)
  expect_match(h, ">Observations, %</span>", fixed = TRUE)
  expect_false(grepl(">missing<", h, fixed = TRUE))
  # other tables keep their headers
  h2 <- as.character(html_table(data.frame(predictor = "bprog", missing = 3)))
  expect_match(h2, ">missing</th>", fixed = TRUE)
})
