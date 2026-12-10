# Builds pdf/NRES470_syllabus.pdf from index.Rmd (the syllabus page).
# Run from the repo root after any change to the syllabus:
#   Rscript code/make_syllabus_pdf.R
# Needs a LaTeX installation (MiKTeX or TinyTeX) and pandoc 2 or later.

site_url <- "https://kevintshoemaker.github.io/NRES-470/"

lines <- readLines("index.Rmd", encoding = "UTF-8")

# the term ("Spring 2027") comes from the page's author line
term <- sub('.*, *(.*)"$', "\\1", grep("^author:", lines, value = TRUE)[1])

# keep the syllabus text only: from the first heading to the first
# maintenance chunk at the bottom of the page
first <- grep("^## ", lines)[1]
last <- grep("^```\\{r echo=FALSE, eval=FALSE\\}", lines)[1] - 1
body <- lines[first:last]

# links to other pages of the site must be full addresses in a PDF
body <- gsub("\\]\\(([A-Za-z0-9_]+\\.html)\\)", paste0("](", site_url, "\\1)"), body)

header <- c(
  "---",
  'title: "NRES 470/670: Applied Population Ecology"',
  paste0('subtitle: "Syllabus, ', term, '"'),
  "output:",
  "  pdf_document:",
  "    latex_engine: xelatex",
  "geometry: margin=1in",
  "fontsize: 11pt",
  "colorlinks: true",
  "---",
  "",
  paste0("*The current version of this syllabus is at <", site_url, ">.*"),
  ""
)

tmp <- file.path(tempdir(), "syllabus_pdf.Rmd")
writeLines(enc2utf8(c(header, body)), tmp, useBytes = TRUE)

rmarkdown::render(
  tmp,
  output_file = "NRES470_syllabus.pdf",
  output_dir = "pdf",
  quiet = TRUE
)
