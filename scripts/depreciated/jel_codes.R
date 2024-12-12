source(here::here("scripts", "0_paths_and_packages.R"))


data <- read_xlsx(here(data_path, "exploration", "jel.xlsx")) %>%
  select(Année, `Codes JEL (à partir de 1995)`) %>%
  rename(year = Année, 
         jel = `Codes JEL (à partir de 1995)`) %>%
  filter(!is.na(jel)) %>%
  mutate(jel = str_replace_all(jel, ",$", "")) %>%
  mutate(code_letter = str_split(jel, ",")) %>%
  unnest(code_letter) %>%
  mutate(code_letter = str_trim(code_letter, "both") %>% str_replace_all(., "^0", "^O"),
         code_letter = str_extract(code_letter, "[A-Z]"))
  

xml <- read_xml(here(data_path, "exploration", "JELcodes.xml")) 

rec <- xml_find_all(xml, "//classification")

# Extracting data in each nodes 
jel_label <- tibble(
  code_letter = xml_text(xml_find_first(rec, ".//code")),
  code = xml_text(xml_find_first(rec, ".//description")))

jel_label <- jel_codes %>%
  mutate(code = str_replace_all(code, " &bull", ""),
         code = str_to_lower(code))


data_with_jel_label <- data %>%
  left_join(jel_codes, by = c("code_letter" = "code_letter")) %>%
  filter(!is.na(code))

data_processed <- data_with_jel_label %>%
  group_by(year, code, code_letter) %>%
  summarise(n = n(), .groups = 'drop') %>%
  group_by(year) %>%
  mutate(total = sum(n),
         percentage = n / total * 100) %>%
  ungroup()


custom_colors <- c(
  "agricultural and natural resource economics; environmental and ecological economics" = "#e6194B",
  "economic development, innovation, technological change, and growth" = "#3cb44b",
  "economic history" = "#ffe119",
  "financial economics" = "#0082c8",
  "health, education, and welfare" = "#f58231",
  "history of economic thought, methodology, and heterodox approaches" = "#911eb4",
  "industrial organization" = "#46f0f0",
  "international economics" = "#f032e6",
  "labor and demographic economics" = "#d2f53c",
  "law and economics" = "#fabebe",
  "macroeconomics and monetary economics" = "#008080",
  "mathematical and quantitative methods" = "#e6beff",
  "microeconomics" = "#aa6e28",
  "other special topics" = "#fffac8",
  "political economy and comparative economic systems" = "#800000",
  "public economics" = "#aaffc3",
  "urban, rural, regional, real estate, and transportation economics" = "#808000",
  "general economics and teaching" = "#ffd8b1",
  "business administration and business economics; marketing; accounting; personnel economics" = "#000080"
)

gg <- data_processed %>%
  ggplot(aes(x = year, y = percentage, fill = code)) +
  geom_bar(stat = "identity") +
  labs(x = "Year", y = "Percentage", title = "Evolution of JEL Codes Used Each Year") +
  scale_fill_manual(values = custom_colors, name = "JEL codes") +  # Using custom colors
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) + 
  theme_minimal()


ggsave("jel_codes.png", plot = gg, path = figures_path, width=16, height=9, dpi=300)
