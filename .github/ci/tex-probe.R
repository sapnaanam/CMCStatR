tools <- Sys.which(c("kpsewhich", "pdflatex", "makeindex"))
print(tools)
if (any(!nzchar(tools))) {
  stop("TeX utilities missing in R PATH: ", paste(names(tools)[!nzchar(tools)], collapse = ", "))
}

invoke <- function(tool, args) {
  output <- system2(tools[[tool]], args, stdout = TRUE, stderr = TRUE)
  cat(paste(output, collapse = "\n"), "\n", sep = "")
  if (!is.null(attr(output, "status")) && attr(output, "status") != 0L) {
    stop(tool, " failed with exit ", attr(output, "status"))
  }
  output
}

invisible(invoke("kpsewhich", "--version"))
for (metric in c("pcrr8t.tfm", "pcrr8c.tfm")) {
  matches <- invoke("kpsewhich", metric)
  if (!any(basename(matches) == metric & file.exists(matches))) {
    stop("kpsewhich did not resolve the expected metric: ", metric)
  }
}
invisible(invoke("pdflatex", "--version"))

scratch <- tempfile("cmcstatr-tex-probe-")
dir.create(scratch)
setwd(scratch)
writeLines(c(
  "\\documentclass{article}",
  "\\usepackage{makeidx}",
  "\\makeindex",
  "\\begin{document}",
  "\\font\\couriertext=pcrr8t",
  "\\font\\couriercaps=pcrr8c",
  "\\setbox0=\\hbox{\\couriertext Courier metrics}",
  "\\setbox0=\\hbox{\\couriercaps 123}",
  "CMCStatR indexed TeX probe.\\index{CMCStatR}",
  "\\printindex",
  "\\end{document}"
), "probe.tex")
latex_args <- c("-interaction=nonstopmode", "-halt-on-error", "-no-shell-escape", "probe.tex")
invisible(invoke("pdflatex", latex_args))
invisible(invoke("makeindex", "probe.idx"))
if (!file.exists("probe.ind") || file.size("probe.ind") <= 0L) {
  stop("makeindex did not produce a nonempty index")
}
render <- invoke("pdflatex", latex_args)
if (!any(grepl("(./probe.ind", render, fixed = TRUE)) ||
    !file.exists("probe.pdf") || file.size("probe.pdf") <= 0L) {
  stop("pdfLaTeX did not read the generated index and produce the probe PDF")
}
cat("R verified both Courier metrics and compiled a PDF containing the generated index.\n")
