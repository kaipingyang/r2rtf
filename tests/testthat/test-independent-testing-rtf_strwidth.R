# create testing example

df <- data.frame(
  x = rep("This is a long sentence", 5),
  y = "short",
  z = "third"
)

tbl <- df |>
  rtf_body(
    text_font = c(1, 9, 1),
    text_font_size = 8,
    text_format = c("i", "b", "b")
  )

strw <- round(r2rtf:::rtf_strwidth(tbl), 5)

size8italic <- round(r2rtf:::with_graphics_device(graphics::strwidth(
  "This is a long sentence",
  units = "inches",
  cex = 2 / 3,
  font = 3,
  family = "Times"
)), 5)

bold <- round(r2rtf:::with_graphics_device(graphics::strwidth(
  "third",
  units = "inches",
  cex = 2 / 3,
  font = 2,
  family = "Times"
)), 5)


test_that("test if width are calculated correctly for case when font size is 8", {
  font_type()

  expect_equal(strw[1, 1], size8italic)
})


test_that("test if width are calculated correctly for case when font format is bold", {
  expect_equal(strw[1, 3], bold)
})


test_that("test if width are calculated correctly for case when font format is italic", {
  expect_equal(strw[1, 1], size8italic)
})


test_that("test if width are calculated correctly for case when 'Courier New' is used", {
  expect_equal(strw[1, 2], round(5 * 8 * 0.52 / 72, 5))
})

test_that("widths match one strwidth() call per cell for mixed fonts, sizes and formats", {
  set.seed(1)
  n <- 40
  words <- c("a", "Adverse event", "Number of subjects (%)", "", "12 (34.5)", "x y z")
  df <- data.frame(
    a = sample(words, n, replace = TRUE),
    b = sample(words, n, replace = TRUE),
    c = sample(words, n, replace = TRUE)
  )
  tbl <- df |>
    rtf_body(
      text_font = c(1, 4, 9),
      text_font_size = c(8, 9, 10),
      text_format = c("", "b", "bi")
    )
  w <- r2rtf:::rtf_strwidth(tbl)

  cex <- as.vector(attr(tbl, "text_font_size")) / r2rtf:::with_graphics_device(graphics::par("ps"))
  fmt <- vapply(strsplit(as.vector(attr(tbl, "text_format")), ""), function(x) sum(c("b", "i") %in% x * 1:2) + 1, numeric(1))
  ft <- font_type()
  fnum <- as.numeric(as.character(factor(as.numeric(attr(tbl, "text_font")), levels = seq_along(ft$type), labels = ft$width_group)))
  txt <- as.character(as.matrix(df))
  ref <- vapply(seq_along(txt), function(i) {
    r2rtf:::with_graphics_device(graphics::strwidth(txt[i], units = "inches", cex = cex[i], font = fmt[i], family = ft[fnum[i], "family"]))
  }, numeric(1))
  ref <- ifelse(fnum %in% 9, nchar(txt) * as.vector(attr(tbl, "text_font_size")) * 0.52 / 72, ref)
  ref <- ref + as.vector(attr(tbl, "text_indent_first")) / 1440
  expect_equal(as.vector(w), ref)
  expect_equal(dim(w), dim(df))
})
