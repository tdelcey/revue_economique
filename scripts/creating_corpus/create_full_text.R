source(here::here("scripts","0_paths_and_packages.R"))


persee <- list.files(path = here(data_path, "raw_source", "gallicagram", "reco_persee"), pattern = "\\.txt$", full.names = TRUE)
cairn <- list.files(path = here(data_path, "raw_source", "gallicagram", "reco_cairn"), pattern = "\\.txt$", full.names = TRUE)

files <- c(persee, cairn)
# create a tibble with the name of the file and the content of the file as the 2 col:

full_text <- tibble()

pb = txtProgressBar(min = 0, max = length(files), initial = 0)

for (i in 1:length(files)) {
  setTxtProgressBar(pb, i)
  tryCatch({
    text <- read_file(files[[i]])
    row <- tibble(
      id = basename(files[[i]]),
      text = text
    )
    full_text <- bind_rows(full_text, row)
  }, error = function(e) {
    message("Error in file: ", files[[i]])
  })
}

saveRDS(full_text, here(clean_corpus_path, "full_text.rds"), compress = TRUE)
write.csv(full_text, here(clean_corpus_path, "full_text.csv"), row.names = FALSE)
