# Load packages and data 

source(here::here("scripts", "paths_and_packages.R"))

full_text <- readRDS(here(clean_corpus_path, "full_text.rds")) %>% 
  mutate(id = str_remove_all(id, "_[:digit:]{4}.txt$")) 

corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds"))

full_text_filtered <- corpus %>% 
  select(id, year, title) %>% 
  left_join(full_text, by = "id") %>% 
  filter(!is.na(text)) 

toc <- readRDS(here(clean_corpus_path, "toc.rds"))


# Matches any digit
digit_pattern <- "\\d"

letter_pattern <- "[A-z]{1}"

# Matches any uppercase Greek letter (Α-Ω)
uppercase_greek_pattern <- "[[\\u0391-\\u03A9]]"

# Matches any lowercase Greek letter (α-ω)
lowercase_greek_pattern <- "[[\\u03B1-\\u03C9]]"

# Matches mathematical operators (including extended operators like ±, ∓, ×, ÷)
operator_pattern <- "[–<>+*%=±∓×÷]+"

# Combines the digit and Greek letter patterns into a single pattern
operand_pattern <- paste0("[", digit_pattern, letter_pattern, uppercase_greek_pattern, lowercase_greek_pattern, "]+")

# Combines everything into the final pattern
math_pattern <- paste0(operand_pattern, "\\s*", operator_pattern, "\\s*", operand_pattern)


#"\\>|\\<|\\+|\\=" 

data_summary <- full_text_filtered %>% 
  group_by(id) %>% 
  reframe(has_math = str_detect(text, math_pattern),
          year) %>% 
  add_count(year) %>% 
  group_by(year, has_math) %>% 
  reframe(nn = n(),
          percentage = nn / n  * 100) %>% 
  unique

gg <- data_summary %>%
  filter(has_math == TRUE) %>%
  ggplot(aes(x = as.integer(year), y = percentage)) +
  geom_point() +
  geom_smooth(se=F, method = 'loess', span = 0.75,
              color = "black", size = 1) +
  labs(title = "Percentage of documents with at least one mathematical operation",
       x = "Year",
       y = "Percentage") +
  theme_light()

ggsave(
  "is_math_operations.jpg",
  device = "jpg",
  plot = gg,
  path = here(figures_path),
  width = 20,
  height = 10
)


data_summary2 <- full_text_filtered %>% 
  group_by(id) %>% 
  reframe(
    num_operations = str_count(text, math_pattern),
    year
  )

gg <- data_summary2 %>%
  group_by(year) %>% 
  reframe(n = mean(num_operations)) %>%
  ggplot(aes(x = as.integer(year), y = n)) +
  geom_point() +
  geom_smooth(se=F, method = 'loess', span = 0.75,
              color = "black", size = 1) +
  labs(title = "Average number of mathematical operations",
       x = "Year",
       y = "") +
  theme_light()

ggsave(
  "average_math_operations.jpg",
  device = "jpg",
  plot = gg,
  path = here(figures_path),
  width = 20,
  height = 10
)

















