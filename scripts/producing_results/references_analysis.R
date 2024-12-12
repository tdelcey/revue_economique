source(here::here("scripts", "paths_and_packages.R"))

# get document type
corpus <- readRDS(here(clean_corpus_path, "re_metadata_1950_2024.rds"))

corpus_type <- corpus %>% 
  mutate(is_varia = ifelse(type == "varia", "Varia", "Special issue")) %>% 
  select(id, is_varia) 
  
# get fields 
field <- read_xlsx(here(clean_corpus_path, "ref_journals.xlsx")) 


#get ref 
cairn_ref <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx"))

# join them 
ref_journals <- cairn_ref %>%
  add_count(`ID_ARTICLE source`, name = "n_ref") %>%
  left_join(corpus_type, by = c("ID_ARTICLE source" = "id")) %>% 
  rename(journal = `Titre revue citée`,
         year = `Année source`,
         id = `ID_ARTICLE source`) %>% 
  mutate(journal = str_to_lower(journal) %>% 
           str_remove(., "^\\s?the") %>% 
           str_trim(., "both")) %>% 
  left_join(field) %>% 
  select(id, journal, field, year, is_varia, n_ref) %>% 
  filter(!is.na(journal),
         !is.na(field)) %>% 
  # add a stronger definition of economics
  mutate(field2 = ifelse(str_detect(journal, "[ée]conom"), "Economics", field)) 

# normalize field 

ref_journals_normalize_weak <- ref_journals %>%
  group_by(field, id) %>% 
  reframe(n = n(),
          n_normalize = n / n_ref,
          n_ref = n_ref,
          year = year) %>% 
  unique


ref_journals_normalize_strong <- ref_journals %>%
  group_by(field2, id) %>% 
  reframe(n = n(),
          n_normalize = n / n_ref,
          n_ref = n_ref,
          year = year) %>% 
  unique %>% 
  rename(field = field2)


# (plot 1: evolution of extra references by field (weak)

field_to_keep <- ref_journals_normalize_weak %>%
  group_by(field) %>% 
  reframe(sum_n = sum(n_normalize)) %>% 
  arrange(desc(sum_n)) %>% 
  slice_max(sum_n, n = 12) %>% 
  distinct(field)

data_summary_weak <- ref_journals_normalize_weak %>%
  mutate(field = ifelse(field %in% field_to_keep$field, field, "Other")) %>%
  group_by(year) %>% 
  mutate(sum_by_year = sum(n_normalize)) %>%
  group_by(field, year) %>% 
  reframe(sum_by_year_field = sum(n_normalize),
          sum_by_year = sum_by_year) %>% 
  unique %>% 
  group_by(field, year) %>% 
  mutate(ratio = sum_by_year_field/sum_by_year*100)

field_levels <- unique(data_summary_weak$field[data_summary_weak$field != "Other"])
color_values <- c("Other" = "grey", setNames(RColorBrewer::brewer.pal(length(field_levels), "Set3"), field_levels))

gg <- data_summary_weak %>%
  filter(!field == "Economics") %>%
  ggplot(aes(x = year, y = ratio, color = field, linetype = field)) +
  # geom_line() 
  geom_smooth(se=F, method = 'loess', linewidth= 2,  span = 0.75) +
  labs(
    title = "Origines des références",
    subtitle = "(% du total des références)",
    x = "",
    y = "") + 
  scale_color_manual(values = color_values) +  # Apply custom color scale
  guides(color = guide_legend(title = "Disciplines"), 
         linetype = guide_legend(title = "Disciplines")) +
  theme_minimal() 


ggsave(
  "extra_references_by_field.jpg",
  plot = gg,
  path = figures_path,
  width = 16,
  height = 9,
  dpi = 300
)

# plot 2: evolution of references total (weak)

data_summary_weak2 <- data_summary_weak %>% 
  mutate(field = ifelse(field == "Economics", "Intra", "Extra")) %>%
  group_by(field, year) %>% 
  reframe(ratio = sum(ratio)) %>% 
  unique 


gg <- data_summary_weak2 %>%
  filter(field == "Extra") %>% 
  ggplot(aes(x = year, y = ratio)) +
  # geom_point() +
  geom_smooth(se=T, method = 'loess', span = 0.75,
              linewidth= 1,
              color = "black",
              fill = "grey",
              alpha = 0.2) +
  labs(
    title = "Références en dehors de l'économie",
    subtitle = "(% du total des références)",
    x = "",
    y = "") +
  theme_minimal()

ggsave(
  "extra_references_weak.jpg",
  plot = gg,
  path = figures_path,
  width = 16,
  height = 9,
  dpi = 300
)

# try with a more restrictive definition of economics

data_summary_strong <- ref_journals_normalize_strong %>%
  mutate(field = ifelse(field %in% field_to_keep$field, field, "Other")) %>%
  group_by(year) %>% 
  mutate(sum_by_year = sum(n_normalize)) %>%
  group_by(field, year) %>% 
  reframe(sum_by_year_field = sum(n_normalize),
          sum_by_year = sum_by_year) %>% 
  unique %>% 
  group_by(field, year) %>% 
  mutate(ratio = sum_by_year_field/sum_by_year*100)

data_summary_strong %>%
  filter(!field == "Economics") %>%
  ggplot(aes(x = year, y = ratio, color = field, linetype = field)) +
  # geom_line() 
  geom_smooth(se=F, method = 'loess', linewidth= 1,  span = 0.75) +
  labs(
    title = "Origines des références (définition forte)",
    subtitle = "(% du total des références)",
    x = "",
    y = "") + 
  guides(color = guide_legend(title = "Disciplines"), 
         linetype = guide_legend(title = "Disciplines")) +
  theme_minimal() 


data_summary_strong2 <- data_summary_strong %>% 
  mutate(field = ifelse(field == "Economics", "Intra", "Extra")) %>%
  group_by(field, year) %>% 
  reframe(ratio = sum(ratio)) %>% 
  unique 


gg <- data_summary_strong2 %>%
  filter(field == "Extra") %>% 
  ggplot(aes(x = year, y = ratio)) +
  # geom_point() +
  geom_smooth(se=T, method = 'loess', span = 0.75,
              linewidth= 1,
              color = "black",
              fill = "grey",
              alpha = 0.2) +
  labs(
    title = "Références en dehors de l'économie (définition forte)",
    subtitle = "(% du total des références)",
    x = "",
    y = "") +
  theme_minimal()


ggsave(
  "extra_references_strong.jpg",
  plot = gg,
  path = figures_path,
  width = 16,
  height = 9,
  dpi = 300
)




# plot 3: evolution of references by type of document


data_summary <- ref_journals %>%
  group_by(field, id) %>% 
  reframe(n = n(),
          n_normalize = n / n_ref,
          n_ref = n_ref,
          is_varia = is_varia) %>% 
  unique %>% 
  mutate(field = ifelse(field %in% field_to_keep$field, field, "Other")) %>%
  group_by(field) %>% 
  mutate(n_year = sum(n_normalize)) %>% 
  group_by(field, is_varia) %>%
  reframe(ratio = sum(n_normalize)/n_year*100,
          n = sum(n_normalize))


gg <- data_summary %>%
  mutate(field_group = ifelse(field == "Economics", "Economics", "Other Fields")) %>%
  ggplot(aes(x = field, y = n, fill = is_varia)) +
  geom_col(position = "dodge") +
  labs(
    title = "Origines des références",
    x = "",
    y = "",
    fill = "Type de document"
  ) +
  ggh4x::facet_grid2(~ field_group, scales = "free", space = "free_x", independent = "y") +
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
        strip.text.x = element_blank())


# gg <- data_summary %>%
#   filter(!field == "Economics") %>%
#   ggplot(aes(x = field, y = n, fill = is_varia)) +
#   geom_col(position = "dodge") +
#   # geom_smooth(se=F, method = 'loess', linewidth=1.5  ) +
#   labs(
#     title = "Origines des références",
#     x = "",
#     y = "",
#     fill = "Type de document"
#   ) +
#   # put x in vertical position 
#   theme_minimal() + 
#   theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) 

ggsave(
  "discipline_par_type_normalize.jpg",
  plot = gg,
  path = figures_path,
  width = 16,
  height = 9,
  dpi = 300
)


# # international 
# 
# language <- cairn_ref %>% 
#   mutate(language = cld2::detect_language(`Chaîne de la référence`)) %>% 
#   rename(year = `Année source`,
#          id = `ID_ARTICLE source`) %>% 
#   select(id, year, language)
# 
# data_summary <- language %>% 
#   mutate(language = ifelse(!str_detect(language, "fr|en") | is.na(language), "Other", language)) %>% 
#   add_count(year) %>% 
#   group_by(year, language) %>% 
#   reframe(nn = n(),
#           percent = nn / n * 100) %>% 
#   unique
#   
# data_summary %>% 
#   ggplot(aes(x = year, y = percent, color = language)) +
#   geom_line() +
#   labs(
#     title = "Langue des références",
#     x = "",
#     y = "",
#     color = "Langue"
#   ) +
#   theme_light()

