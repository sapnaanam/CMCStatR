cmc_breakpoint_fixture <- function() {
  x <- seq(0.001, 0.012, length.out = 14)
  data.frame(
    Concentration = x,
    Absorbance = ifelse(x <= 0.006, 0.08 + 15 * x, 0.17 + 3 * (x - 0.006)) +
      c(-0.001, 0.001, 0, -0.001, 0.001, 0, 0.001, -0.001, 0,
        0.001, -0.001, 0, 0.001, -0.001)
  )
}

cmc_no_breakpoint_fixture <- function() {
  x <- seq(0.001, 0.012, length.out = 14)
  data.frame(
    Concentration = x,
    Absorbance = 0.05 + 12 * x + c(-0.0005, 0.0004, -0.0002, 0.0003, 0,
      -0.0004, 0.0002, -0.0003, 0.0004, -0.0002, 0.0001, -0.0001,
      0.0002, -0.0003)
  )
}

cmc_fixture_workbook <- function(data = cmc_breakpoint_fixture()) {
  path <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(data, path)
  path
}
