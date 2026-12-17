# render app text and vignettes to word for review and translation

list.files("inst/app_text", pattern = "*.md", full.names = TRUE) |>
  purrr::map(\(x){
  rmarkdown::render(
    x,
    output_format = "word_document",
    output_file = paste0(tools::file_path_sans_ext(basename(x)), ".docx"),
    output_dir = "inst/app_text/to_review/")
})

list.files("vignettes", pattern = "*.Rmd", full.names = TRUE) |>
  purrr::map(\(x){
    rmarkdown::render(
      x,
      output_format = bookdown::word_document2(),
      output_file = paste0(tools::file_path_sans_ext(basename(x)), ".docx"),
      output_dir = "inst/app_text/to_review/")
  })
