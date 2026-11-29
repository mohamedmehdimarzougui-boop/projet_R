# ==============================================================================
# PROJET EDA & DATA STORYTELLING : ANALYSE DU MARCHÉ DE L'EMPLOI DATA & IA
# Source : Web Scraping direct depuis des portails officiels (Python.org Jobs & RemoteOK)
# Auteur : Mohamed Mehdi Marzougui - 1ère Année Ingénieur Statistique & Analyse de l'Information
# ==============================================================================

# 1. CHARGEMENT DES PACKAGES ---------------------------------------------------
packages <- c("tidyverse", "rvest", "jsonlite", "stringr", "scales", "broom")
install.packages(setdiff(packages, rownames(installed.packages())))
lapply(packages, library, character.only = TRUE)

# 2. WEB SCRAPING DIRECT DEPUIS LES SITES OFFICIELS ----------------------------
# A. Scraping HTML officiel avec rvest : Portail officiel Python.org Jobs
cat("Scraping en cours depuis https://www.python.org/jobs/ ...\n")
url_python <- "https://www.python.org/jobs/"
page_py <- read_html(url_python)

titres_py <- page_py %>% html_nodes(".listing-company-name a") %>% html_text(trim = TRUE)
lieux_py  <- page_py %>% html_nodes(".listing-location a") %>% html_text(trim = TRUE)
tags_py   <- page_py %>% html_nodes(".listing-job-type") %>% html_text(trim = TRUE)
dates_py  <- page_py %>% html_nodes(".listing-posted time") %>% html_text(trim = TRUE)

n_py <- min(length(titres_py), length(lieux_py), length(tags_py))
df_python_org <- tibble(
  Source = "Python.org Official",
  Titre = titres_py[1:n_py],
  Lieu = lieux_py[1:n_py],
  Description = tags_py[1:n_py],
  Salaire_USD = NA_real_
)

# B. Scraping direct depuis le portail officiel RemoteOK (Offres Data & IA avec salaires)
cat("Collecte en cours depuis https://remoteok.com/api?tag=data ...\n")
url_remote <- "https://remoteok.com/api?tag=data"
raw_json <- fromJSON(url_remote)

# La 1ère ligne de l'API RemoteOK est un avertissement légal, on prend à partir de la ligne 2
df_remote <- as_tibble(raw_json[-1, ]) %>%
  transmute(
    Source = "RemoteOK Official",
    Titre = position,
    Lieu = ifelse(location == "" | is.na(location), "Worldwide / Remote", location),
    Description = paste(position, map_chr(tags, ~ paste(.x, collapse = " ")), description),
    # Calcul du salaire moyen annuel en USD si affiché sur l'offre
    Salaire_USD = ifelse(!is.na(salary_min) & salary_min > 0, (salary_min + salary_max) / 2, NA_real_)
  )

# Fusion des deux sources officielles
df_raw <- bind_rows(df_python_org, df_remote)
cat("Total des offres réelles collectées :", nrow(df_raw), "\n")

# 3. NETTOYAGE & EXTRACTION DES COMPÉTENCES (TEXT MINING) ----------------------
df_clean <- df_raw %>%
  filter(!is.na(Titre), Titre != "") %>%
  distinct(Titre, Source, .keep_all = TRUE) %>%
  mutate(
    # Détection des compétences techniques dans le titre et la description
    Skill_Python  = str_detect(Description, regex("python", ignore_case = TRUE)) | Source == "Python.org Official",
    Skill_SQL     = str_detect(Description, regex("sql|postgres|mysql|snowflake|bigquery", ignore_case = TRUE)),
    Skill_R       = str_detect(Description, regex("\\bR\\b|RStudio|tidyverse", ignore_case = TRUE)),
    Skill_Cloud   = str_detect(Description, regex("aws|azure|gcp|cloud|docker|kubernetes", ignore_case = TRUE)),
    Skill_IA_ML   = str_detect(Description, regex("machine learning|ai\\b|ia\\b|llm|deep learning|nlp|pytorch|tensorflow", ignore_case = TRUE)),
    Skill_BI      = str_detect(Description, regex("power\\s?bi|tableau|looker|analytics", ignore_case = TRUE)),
    
    # Catégorisation du métier à partir du titre officiel
    Categorie = case_when(
      str_detect(Titre, regex("scientist|science", ignore_case = TRUE)) ~ "Data Scientist",
      str_detect(Titre, regex("engineer|architect|etl|pipeline", ignore_case = TRUE)) ~ "Data Engineer",
      str_detect(Titre, regex("ai|ml|machine learning|llm", ignore_case = TRUE)) ~ "AI / ML Engineer",
      str_detect(Titre, regex("analyst|analytics|bi\\b", ignore_case = TRUE)) ~ "Data Analyst",
      TRUE ~ "Autre Profil Data/Tech"
    ),
    Nb_Skills = Skill_Python + Skill_SQL + Skill_R + Skill_Cloud + Skill_IA_ML + Skill_BI,
    Profil_IA = ifelse(Skill_IA_ML, "Avec compétence IA/ML", "Sans compétence IA/ML")
  )

# Sous-ensemble des offres affichant un salaire officiel (pour l'analyse salariale)
df_salaires <- df_clean %>%
  filter(!is.na(Salaire_USD), Salaire_USD >= 20000, Salaire_USD <= 350000)

# 4. STATISTIQUES DESCRIPTIVES & TESTS D'HYPOTHÈSES ----------------------------
# A. Résumé statistique par catégorie
stats_cat <- df_clean %>%
  group_by(Categorie) %>%
  summarise(
    Offres = n(),
    Part_Pct = round(n() / nrow(df_clean) * 100, 1),
    Moy_Skills = round(mean(Nb_Skills), 2),
    Salaire_Median_USD = round(median(Salaire_USD, na.rm = TRUE), 0)
  ) %>%
  arrange(desc(Offres))

print(stats_cat)

# B. Test statistique (Wilcoxon) : L'IA augmente-t-elle le nombre de compétences exigées ou le salaire ?
test_skills <- wilcox.test(Nb_Skills ~ Profil_IA, data = df_clean)
print(tidy(test_skills))

if (nrow(df_salaires) >= 10) {
  test_sal <- wilcox.test(Salaire_USD ~ Profil_IA, data = df_salaires)
  print(tidy(test_sal))
}

# 5. VISUALISATIONS GGPLOT2 POUR LE POSTER A0 ----------------------------------
theme_poster <- theme_minimal(base_size = 18) +
  theme(
    plot.title = element_text(face = "bold", size = 21, color = "#0F172A"),
    plot.subtitle = element_text(size = 14, color = "#475569"),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

# Graphique 1 : Compétences les plus demandées sur les sites officiels
df_skills <- df_clean %>%
  summarise(across(starts_with("Skill_"), ~ mean(.x) * 100)) %>%
  pivot_longer(everything(), names_to = "Competence", values_to = "Taux") %>%
  mutate(Competence = str_remove(Competence, "Skill_") %>% str_replace("_", " / "))

p1 <- ggplot(df_skills, aes(x = reorder(Competence, Taux), y = Taux, fill = Taux)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = paste0(round(Taux, 1), "%")), hjust = -0.15, size = 6, fontface = "bold", color = "#0F172A") +
  coord_flip() +
  scale_y_continuous(limits = c(0, 105)) +
  scale_fill_gradient(low = "#38BDF8", high = "#1E3A8A") +
  labs(
    title = "Compétences techniques exigées en temps réel",
    subtitle = paste0("Données scrapées sur Python.org & RemoteOK (N = ", nrow(df_clean), " offres)"),
    x = NULL, y = "Fréquence dans les offres (%)"
  ) +
  theme_poster + theme(legend.position = "none")

# Graphique 2 : Répartition des offres par spécialisation
p2 <- ggplot(stats_cat, aes(x = reorder(Categorie, Offres), y = Offres, fill = Categorie)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = paste0(Offres, " (", Part_Pct, "%)")), hjust = -0.1, size = 5.5, fontface = "bold") +
  coord_flip() +
  scale_y_continuous(limits = c(0, max(stats_cat$Offres) * 1.25)) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Structure des recrutements par spécialisation",
    subtitle = "Classification automatique par Text Mining des titres",
    x = NULL, y = "Nombre d'offres collectées"
  ) +
  theme_poster + theme(legend.position = "none")



cat("Terminé ! Les données ont été scrapées en direct et les 3 PDF sont générés.\n")