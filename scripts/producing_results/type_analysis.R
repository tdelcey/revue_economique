source(here::here("scripts", "paths_and_packages.R"))

# get document type
corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds"))





language <- corpus %>% 
  filter(!type == "varia" | !type == "numéro spécial",
         year < 2000) %>% 
  reframe(language = cld2::detect_language(title),
          title,
          year)

language %>% 
  count(language, year) %>% 
  filter(!is.na(language)) %>%
  mutate(language = ifelse(str_detect(language, "fr|en|de"), language, "Other")) %>% 
  ggplot(aes(x = year, y = n, fill = language)) +
  geom_col() + 
  labs(title = "Language of the document",
       x = "",
       y = "",
       fill = "Language") +
  theme_light()


# gender of recensions avant 1980 

# special and varia issue by issue and by decade 

# 