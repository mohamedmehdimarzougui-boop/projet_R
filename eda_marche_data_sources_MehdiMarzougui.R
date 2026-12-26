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

# Graphique 1 : Compétences les plus demandées

df_skills <- df_clean %>%
  summarise(across(starts_with("Skill_"), 
                   ~ mean(.x, na.rm = TRUE) * 100)) %>%
  pivot_longer(
    everything(),
    names_to = "Competence",
    values_to = "Taux"
  ) %>%
  mutate(
    Competence = str_remove(Competence, "Skill_") %>%
      str_replace("_", " / ")
  )

# Création du graphique

p1 <- ggplot(df_skills, aes(
  x = reorder(Competence, Taux),
  y = Taux,
  fill = Taux
)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(round(Taux, 1), "%")),
    hjust = -0.15,
    size = 6,
    fontface = "bold",
    color = "#0F172A"
  ) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 115)) +
  scale_fill_gradient(low = "#38BDF8", high = "#1E3A8A") +
  labs(
    title = "Compétences techniques mentionnées",
    subtitle = paste0(
      "Python.org & RemoteOK (N = ",
      nrow(df_clean), " offres)"
    ),
    x = NULL,
    y = "Fréquence dans les offres (%)"
  ) +
  theme_poster +
  theme(legend.position = "none")

# Affichage du graphique

print(p1)

# Graphique 2 : Répartition des offres par spécialisation

p2 <- ggplot(stats_cat, aes(
  x = reorder(Categorie, Offres),
  y = Offres,
  fill = Categorie
)) +
  geom_col(width = 0.65) +
  geom_text(
    aes(label = paste0(Offres, " (", Part_Pct, "%)")),
    hjust = -0.1,
    size = 5.5,
    fontface = "bold"
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(0, max(stats_cat$Offres) * 1.35)
  ) +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Répartition des offres par spécialisation",
    subtitle = "Classification automatique des titres",
    x = NULL,
    y = "Nombre d'offres collectées"
  ) +
  theme_poster +
  theme(legend.position = "none")

# Affichage du graphique

print(p2)

# Exportation des graphiques en PDF

ggsave(
  "graphique_1_competences.pdf",
  plot = p1,
  width = 12,
  height = 7
)

ggsave(
  "graphique_2_specialisations.pdf",
  plot = p2,
  width = 12,
  height = 7
)

cat("Terminé ! Les deux graphiques PDF sont générés.\n")
# ==============================================================================
# 6. EXTENSION – NOUVELLE COLLECTE, TEXT MINING ET SHINY
# Le code précédent est conservé intégralement.
# Si la collecte initiale échoue, sélectionner cette section dans RStudio
# et l'exécuter indépendamment. Les flux évoluent : le N peut être différent.
# ==============================================================================
packages_ext <- c("tidyverse","rvest","xml2","jsonlite","tidytext","shiny","DT")
missing_ext <- setdiff(packages_ext, rownames(installed.packages()))
if(length(missing_ext)) install.packages(missing_ext)
invisible(lapply(packages_ext, library, character.only=TRUE))

nettoyer_html <- function(s) {
  s <- ifelse(is.na(s),"",s)
  purrr::map_chr(s, function(z) {
    tryCatch(rvest::html_text2(xml2::read_html(paste0("<div>",z,"</div>"))),
             error=function(e) z)
  }) |> stringr::str_squish()
}
safe_collect <- function(fun, source) {
  tryCatch(fun(),error=function(e) {
    warning(paste(source,conditionMessage(e)))
    tibble(Source=character(),Titre=character(),Description=character(),URL=character())
  })
}
python_ext <- safe_collect(function() {
  doc <- xml2::read_xml("https://www.python.org/jobs/feed/rss/")
  it <- xml2::xml_find_all(doc,".//item")
  tibble(Source="Python.org",
    Titre=stringr::str_remove(xml2::xml_text(xml2::xml_find_first(it,"title")),", [^,]+$"),
    URL=xml2::xml_text(xml2::xml_find_first(it,"link")),
    Description=xml2::xml_text(xml2::xml_find_first(it,"description")))
},"Python.org")
remote_ext <- function(url) safe_collect(function() {
  j <- jsonlite::fromJSON(url)
  if(nrow(j)<2) return(tibble(Source=character(),Titre=character(),Description=character(),URL=character()))
  j <- j[-1, ,drop=FALSE]
  transmute(as_tibble(j),Source="RemoteOK",Titre=position,URL=url,Description=description)
},"RemoteOK")
remotive_ext <- safe_collect(function(){
  j <- jsonlite::fromJSON("https://remotive.com/api/remote-jobs")$jobs
  if(is.null(j)||nrow(j)==0) return(tibble(Source=character(),Titre=character(),Description=character(),URL=character()))
  transmute(as_tibble(j),Source="Remotive",Titre=title,URL=url,Description=description)
},"Remotive")

# C. Sources complémentaires : API publique Arbeitnow et RSS We Work Remotely.
# Le nombre de pages est réglable. 10 pages = corpus plus large.
# Un délai d'une seconde entre appels évite les requêtes trop rapprochées.
n_pages_arbeit <- 10L

arbeitnow_ext <- function(n_pages = n_pages_arbeit) {
  purrr::map_dfr(seq_len(n_pages), function(i) {
    if (i > 1L) Sys.sleep(1)
    cat("Collecte Arbeitnow, page", i, "/", n_pages, "\n")
    safe_collect(function() {
      j <- jsonlite::fromJSON(paste0(
        "https://www.arbeitnow.com/api/job-board-api?page=", i
      ))$data
      if (is.null(j) || NROW(j) == 0L) {
        return(tibble(Source=character(),Titre=character(),
                      Description=character(),URL=character()))
      }
      dplyr::transmute(tibble::as_tibble(j),
        Source="Arbeitnow",
        Titre=as.character(title),
        URL=as.character(url),
        Description=as.character(description))
    }, paste("Arbeitnow page", i))
  })
}

wwr_ext <- safe_collect(function() {
  cat("Collecte We Work Remotely (RSS)...\n")
  doc <- xml2::read_xml("https://weworkremotely.com/remote-jobs.rss")
  it <- xml2::xml_find_all(doc,".//item")
  if(!length(it)) return(tibble(Source=character(),Titre=character(),
                               Description=character(),URL=character()))
  tibble(
    Source="We Work Remotely",
    Titre=stringr::str_remove(
      xml2::xml_text(xml2::xml_find_first(it,"title")), "^[^:]+:\\s*"),
    URL=stringr::str_remove(
      xml2::xml_text(xml2::xml_find_first(it,"link")), "[?#].*$"),
    Description=xml2::xml_text(xml2::xml_find_first(it,"description"))
  )
},"We Work Remotely")

arbeit_ext <- arbeitnow_ext()


corpus_ext <- bind_rows(python_ext,remote_ext("https://remoteok.com/api"),
                        remote_ext("https://remoteok.com/api?tag=data"),remotive_ext,
                        arbeit_ext,wwr_ext) |>
  filter(!is.na(Titre),!is.na(URL),URL!="") |>
  mutate(URL=stringr::str_remove(URL,"[?#].*$"), URL=stringr::str_remove(URL,"/$")) |>
  distinct(URL,.keep_all=TRUE) |>
  mutate(Categorie=case_when(
    str_detect(Titre,regex("\\bdata scientist\\b|\\bdata science\\b",ignore_case=TRUE)) ~ "Data Scientist",
    str_detect(Titre,regex("\\bdata engineer\\b|\\bdata pipelines?\\b|\\bdata architect\\b|\\bdata/ml engineer\\b",ignore_case=TRUE)) ~ "Data Engineer",
    str_detect(Titre,regex("\\bdata analyst\\b|\\bbusiness intelligence analyst\\b",ignore_case=TRUE)) ~ "Data Analyst",
    str_detect(Titre,regex("\\b(machine learning|ml|ai|agentic)\\b.*\\b(engineer|developer|scientist)\\b|\\b(engineer|developer|scientist)\\b.*\\b(machine learning|ml|ai|agentic)\\b",ignore_case=TRUE)) ~ "IA / ML Engineer",
    str_detect(Titre,regex("\\bresearch (scientist|engineer)\\b|\\bimage analysis software engineer\\b|\\bsemantic search\\b",ignore_case=TRUE)) ~ "Recherche appliquée",
    TRUE ~ NA_character_))
print(corpus_ext |> group_by(Source) |> summarise(Examinees=n(),Retenues=sum(!is.na(Categorie))))
data_ext <- corpus_ext |> filter(!is.na(Categorie)) |>
  mutate(Description=nettoyer_html(Description),Texte=paste(Titre,Description),id=row_number())
if(nrow(data_ext)==0) stop("Aucune offre pertinente : relancer la collecte plus tard.")

skill_ext <- c("Python"="\\bpython\\b","SQL"="\\b(sql|postgres(?:ql)?|mysql|snowflake|bigquery)\\b",
  "R"="(?-i:\\bR\\b)|\\b(rstudio|tidyverse)\\b",
  "Cloud"="\\b(aws|azure|gcp|cloud|docker|kubernetes)\\b",
  "IA / ML"="\\b(machine learning|ai|ia|llm|deep learning|nlp|pytorch|tensorflow)\\b",
  "BI"="\\b(power\\s?bi|tableau|looker|business intelligence)\\b")
for(nm in names(skill_ext)) data_ext[[nm]] <- as.integer(str_detect(data_ext$Texte,regex(skill_ext[[nm]],ignore_case=TRUE)))

# Mots vides anglais : liste sklearn utilisée pour produire le poster,
# incluse ci-dessous pour obtenir la même méthode sans dépendance Python.
stop_ext <- c("a", "ability", "able", "about", "above", "across", "after", "afterwards", "again", "against", "all", "almost",
  "alone", "along", "already", "also", "although", "always", "am", "among", "amongst", "amoungst", "amount", "an",
  "and", "another", "any", "anyhow", "anyone", "anything", "anyway", "anywhere", "apply", "are", "around", "as",
  "at", "back", "based", "be", "became", "because", "become", "becomes", "becoming", "been", "before", "beforehand",
  "behind", "being", "below", "benefits", "beside", "besides", "between", "beyond", "bill", "both", "bottom", "but",
  "by", "call", "can", "candidate", "candidates", "cannot", "cant", "co", "committed", "company", "con", "could",
  "couldnt", "cry", "de", "describe", "detail", "develop", "development", "do", "done", "down", "due", "during",
  "each", "eg", "eight", "either", "eleven", "else", "elsewhere", "employees", "employer", "employment", "empty", "enough",
  "ensure", "environment", "equal", "etc", "even", "ever", "every", "everyone", "everything", "everywhere", "excellent", "except",
  "experience", "few", "fifteen", "fifty", "fill", "find", "fire", "first", "five", "for", "former", "formerly",
  "forty", "found", "four", "from", "front", "full", "further", "get", "give", "go", "had", "has",
  "hasnt", "have", "he", "help", "hence", "her", "here", "hereafter", "hereby", "herein", "hereupon", "hers",
  "herself", "him", "himself", "hiring", "his", "how", "however", "hundred", "i", "ie", "if", "in",
  "inc", "including", "indeed", "interest", "into", "is", "it", "its", "itself", "job", "jobs", "join",
  "keep", "knowledge", "last", "latter", "latterly", "least", "less", "looking", "ltd", "made", "make", "many",
  "may", "me", "meanwhile", "might", "mill", "mine", "more", "moreover", "most", "mostly", "move", "much",
  "must", "my", "myself", "name", "namely", "neither", "never", "nevertheless", "new", "next", "nine", "no",
  "nobody", "none", "noone", "nor", "not", "nothing", "now", "nowhere", "of", "off", "often", "on",
  "once", "one", "only", "onto", "opportunities", "opportunity", "or", "other", "others", "otherwise", "our", "ours",
  "ourselves", "out", "over", "own", "part", "people", "per", "perhaps", "please", "position", "preferred", "professional",
  "provide", "put", "qualifications", "rather", "re", "related", "relevant", "remote", "required", "requirements", "responsibilities", "role",
  "roles", "salary", "same", "see", "seem", "seemed", "seeming", "seems", "serious", "several", "she", "should",
  "show", "side", "since", "sincere", "six", "sixty", "skills", "so", "some", "somehow", "someone", "something",
  "sometime", "sometimes", "somewhere", "still", "strong", "such", "support", "system", "take", "team", "teams", "ten",
  "than", "that", "the", "their", "them", "themselves", "then", "thence", "there", "thereafter", "thereby", "therefore",
  "therein", "thereupon", "these", "they", "thick", "thin", "third", "this", "those", "though", "three", "through",
  "throughout", "thru", "thus", "time", "to", "together", "too", "top", "toward", "towards", "twelve", "twenty",
  "two", "un", "under", "until", "up", "upon", "us", "use", "using", "very", "via", "was",
  "we", "well", "were", "what", "whatever", "when", "whence", "whenever", "where", "whereafter", "whereas", "whereby",
  "wherein", "whereupon", "wherever", "whether", "which", "while", "whither", "who", "whoever", "whole", "whom", "whose",
  "why", "will", "with", "within", "without", "work", "working", "would", "year", "years", "yet", "you",
  "your", "yours", "yourself", "yourselves")
frequences_ext <- function(d) {
  tibble(Competence=names(skill_ext),Offres=as.integer(colSums(d[,names(skill_ext),drop=FALSE])),
         Taux=100*Offres/nrow(d)) |> arrange(desc(Offres))
}
mots_ext <- function(d) {
  d |> select(id,Texte) |>
    mutate(Mot=str_extract_all(str_to_lower(Texte),"[a-z]{3,}")) |>
    select(id,Mot) |> unnest(Mot) |> filter(!Mot %in% stop_ext) |>
    distinct(id,Mot) |> count(Mot,name="Offres") |>
    arrange(desc(Offres),Mot) |> slice_head(n=12)
}
co_ext <- function(d) as.data.frame(as.table(crossprod(as.matrix(d[,names(skill_ext),drop=FALSE]))))
theme_ext <- theme_minimal(base_size=13)+theme(panel.grid.minor=element_blank(),panel.grid.major.y=element_blank())
p_skill_ext <- function(d) ggplot(frequences_ext(d),aes(reorder(Competence,Taux),Taux))+
  geom_col(fill="#285B9F")+geom_text(aes(label=sprintf("%.1f%%",Taux)),hjust=-.1)+
  coord_flip()+scale_y_continuous(limits=c(0,110))+labs(x=NULL,y="% des offres",title="Compétences mentionnées")+theme_ext
p_cat_ext <- function(d) ggplot(count(d,Categorie,name="Offres"),aes(reorder(Categorie,Offres),Offres))+
  geom_col(fill="#258D8A")+geom_text(aes(label=Offres),hjust=-.15)+coord_flip()+
  scale_y_continuous(expand=expansion(mult=c(0,.18)))+labs(x=NULL,y="Nombre d'offres",title="Spécialisations")+theme_ext
p_words_ext <- function(d) ggplot(mots_ext(d),aes(reorder(Mot,Offres),Offres))+
  geom_col(fill="#285B9F")+coord_flip()+labs(x=NULL,y="Nombre d'offres contenant le terme",title="Text Mining : termes fréquents")+theme_ext
p_co_ext <- function(d) ggplot(co_ext(d),aes(Var1,Var2,fill=Freq))+
  geom_tile(color="white")+geom_text(aes(label=Freq))+scale_fill_gradient(low="#E8F0FB",high="#527DB4")+
  labs(x=NULL,y=NULL,fill="Offres",title="Cooccurrence des compétences")+theme_ext+
  theme(axis.text.x=element_text(angle=40,hjust=1))
dir.create("figures_extension",showWarnings=FALSE)
ggsave("figures_extension/competences.pdf",p_skill_ext(data_ext),width=10,height=5)
ggsave("figures_extension/specialisations.pdf",p_cat_ext(data_ext),width=10,height=5)
ggsave("figures_extension/text_mining.pdf",p_words_ext(data_ext),width=10,height=6)
ggsave("figures_extension/cooccurrences.pdf",p_co_ext(data_ext),width=8,height=7)
write.csv(data_ext |> select(Source,Titre,URL,Categorie,all_of(names(skill_ext))),
          "offres_extension.csv",row.names=FALSE,fileEncoding="UTF-8")

# ==============================================================================
# 6 BIS. VISUALISATIONS COMPLEMENTAIRES (même corpus data_ext)
# Aucun nouveau scraping, aucune modification des anciennes variables.
# ==============================================================================

# A. Soft skills explicites dans le texte (dictionnaire exploratoire).
soft_ext <- c(
  "Communication" = "\\b(communication skills|strong communication|excellent communication|communicate effectively|communication efficace|kommunikationsstärke)\\b",
  "Travail en équipe" = "\\b(teamwork|team player|collaborative|collaboration|travail en équipe|esprit d.équipe|teamfähigkeit)\\b",
  "Résolution de problèmes" = "\\b(problem[- ]solving|problem solver|résolution de problèmes|problemlösung)\\b",
  "Pensée analytique" = "\\b(analytical thinking|analytical skills|pensée analytique|esprit analytique|analytisches denken)\\b",
  "Autonomie" = "\\b(self[- ]starter|self[- ]motivated|work independently|autonomy|autonomie|eigeninitiative)\\b",
  "Adaptabilité" = "\\b(adaptability|adaptable|flexibility|resilience|adaptabilité|flexibilité|anpassungsfähigkeit)\\b",
  "Leadership" = "\\b(leadership|mentoring|mentor|führungskompetenz)\\b",
  "Rigueur" = "\\b(attention to detail|detail[- ]oriented|attention aux détails|rigueur|sorgfalt)\\b"
)

p_soft_ext <- function(d) {
  texte <- dplyr::coalesce(as.character(d$Texte), "")
  n <- nrow(d)
  q <- tibble::tibble(
    Competence = names(soft_ext),
    Offres = vapply(soft_ext, function(pat) {
      sum(stringr::str_detect(texte, stringr::regex(pat, ignore_case=TRUE)))
    }, integer(1))
  ) |>
    dplyr::mutate(Taux = 100 * Offres / max(n,1))
  
  ggplot(q, aes(reorder(Competence,Taux), Taux)) +
    geom_segment(aes(xend=reorder(Competence,Taux), y=0, yend=Taux),
                 color="#9CB5D1", linewidth=1.4) +
    geom_point(size=4.5, color="#258D8A") +
    geom_text(aes(label=paste0(Offres," (",sprintf("%.1f",Taux)," %)")),
              hjust=-0.15,size=3.5,color="#151B4C") +
    coord_flip() +
    scale_y_continuous(limits=c(0,120),breaks=seq(0,100,25)) +
    labs(title="Soft skills mentionnées",
         subtitle=paste("Dictionnaire exploratoire —",n,"offres"),
         x=NULL, y="% des offres") +
    theme_ext
}

# B. Heatmap : compétences techniques par spécialisation.
# Chaque cellule = % des offres du métier mentionnant la compétence.
p_heat_metier_ext <- function(d) {
  q <- d |>
    dplyr::group_by(Categorie) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(names(skill_ext)),
      ~ 100 * mean(.x, na.rm=TRUE)), .groups="drop") |>
    tidyr::pivot_longer(-Categorie,names_to="Competence",values_to="Taux")
  
  ggplot(q,aes(Competence,Categorie,fill=Taux)) +
    geom_tile(color="white",linewidth=1) +
    geom_text(aes(label=ifelse(is.finite(Taux),sprintf("%.0f %%",Taux),"N/A")),
              color="#151B4C",size=3.6) +
    scale_fill_gradient(low="#F0F5FA",high="#67A4D6",limits=c(0,100),na.value="#DDDDDD") +
    labs(title="Compétences techniques par métier",
         subtitle="Pourcentages calculés dans chaque spécialisation",
         x=NULL,y=NULL,fill="%") +
    theme_ext +
    theme(axis.text.x=element_text(angle=30,hjust=1))
}

# C. Réseau de cooccurrence (Jaccard). Aucun package supplémentaire.
# Jaccard = offres contenant A et B / offres contenant A ou B.
p_reseau_ext <- function(d) {
  m <- as.matrix(d[,names(skill_ext),drop=FALSE])
  m[is.na(m)] <- 0
  co <- crossprod(m > 0)
  counts <- diag(co)
  union <- outer(counts,counts,"+") - co
  jac <- ifelse(union>0,co/union,0)
  
  angle <- seq(0,2*pi,length.out=length(counts)+1)[- (length(counts)+1)]
  noeuds <- tibble::tibble(
    Competence=names(skill_ext), x=cos(angle), y=sin(angle),
    Offres=as.numeric(counts)
  )
  idx <- which(upper.tri(co) & co >= 2, arr.ind=TRUE)
  liens <- tibble::tibble(
    x=noeuds$x[idx[,1]],y=noeuds$y[idx[,1]],
    xend=noeuds$x[idx[,2]],yend=noeuds$y[idx[,2]],
    Jaccard=jac[idx],Commun=co[idx]
  )
  
  ggplot() +
    geom_segment(data=liens,
                 aes(x=x,y=y,xend=xend,yend=yend,linewidth=Jaccard),
                 color="#7399BE",alpha=.8) +
    geom_point(data=noeuds,aes(x=x,y=y,size=Offres),
               color="#285B9F",alpha=.92) +
    geom_text(data=noeuds,aes(x=1.22*x,y=1.22*y,label=Competence),
              color="#151B4C",fontface="bold",size=3.8) +
    scale_size_continuous(range=c(2,10),name="Offres") +
    scale_linewidth_continuous(range=c(.4,3),limits=c(0,1),name="Jaccard") +
    coord_equal(xlim=c(-1.55,1.55),ylim=c(-1.50,1.50),clip="off") +
    labs(title="Réseau des compétences techniques",
         subtitle="Lien affiché si au moins 2 offres mentionnent les deux compétences") +
    theme_void(base_size=13) +
    theme(plot.title=element_text(face="bold"),legend.position="bottom",
          plot.margin=margin(12,18,12,18))
}

# D. TF-IDF : mots distinctifs par spécialisation.
# Si une seule spécialisation est filtrée, le contraste TF-IDF n'a plus de sens.
p_tfidf_ext <- function(d) {
  if (dplyr::n_distinct(d$Categorie)<2) {
    return(ggplot() + annotate("text",x=0,y=0,
      label="Sélectionner au moins deux métiers pour comparer les termes.",size=4) +
      theme_void())
  }
  
  q <- d |>
    dplyr::select(id,Categorie,Texte) |>
    dplyr::mutate(Mot=stringr::str_extract_all(
      stringr::str_to_lower(dplyr::coalesce(Texte,"")),"[a-z]{3,}")) |>
    dplyr::select(id,Categorie,Mot) |>
    tidyr::unnest(Mot) |>
    dplyr::filter(!Mot %in% stop_ext) |>
    dplyr::count(Categorie,Mot,name="n")
  
  if (nrow(q)==0 || dplyr::n_distinct(q$Categorie)<2) {
    return(ggplot()+annotate("text",x=0,y=0,label="Texte insuffisant pour le TF-IDF")+theme_void())
  }
  
  q <- q |>
    tidytext::bind_tf_idf(Mot,Categorie,n) |>
    dplyr::filter(tf_idf>0) |>
    dplyr::group_by(Categorie) |>
    dplyr::slice_max(tf_idf,n=5,with_ties=FALSE) |>
    dplyr::ungroup()
  
  if(nrow(q)==0) return(ggplot()+annotate("text",x=0,y=0,
     label="Aucun terme distinctif trouvé")+theme_void())
  
  ggplot(q,aes(tidytext::reorder_within(Mot,tf_idf,Categorie),tf_idf)) +
    geom_col(fill="#258D8A",width=.7) +
    coord_flip() +
    facet_wrap(~Categorie,scales="free_y",ncol=2) +
    tidytext::scale_x_reordered() +
    labs(title="TF-IDF : termes distinctifs par métier",
         subtitle="Maximum 5 termes par spécialisation (analyse exploratoire)",
         x=NULL,y="TF-IDF") +
    theme_ext
}

# Affichage et exportation directe des quatre nouvelles figures.
# Exécuter ce bloc après data_ext et avant le lancement Shiny.
p_soft <- p_soft_ext(data_ext)
p_heat <- p_heat_metier_ext(data_ext)
p_reseau <- p_reseau_ext(data_ext)
p_tfidf <- p_tfidf_ext(data_ext)

print(p_soft)
print(p_heat)
print(p_reseau)
print(p_tfidf)

dir.create("figures_extension", showWarnings=FALSE)
ggsave("figures_extension/soft_skills.pdf", p_soft, width=10,height=6)
ggsave("figures_extension/heatmap_metiers.pdf", p_heat, width=10,height=6)
ggsave("figures_extension/reseau_competences.pdf", p_reseau, width=10,height=8)
ggsave("figures_extension/tfidf_metiers.pdf", p_tfidf, width=12,height=9)

cat("4 visualisations complémentaires générées dans figures_extension.\n")



# 6 TER. Analyse des nouvelles sources (collecte complète, non filtrée).
source_summary_ext <- function() {
  ref <- tibble::tibble(Source=c("Python.org","RemoteOK","Remotive",
                              "Arbeitnow","We Work Remotely"))
  ref |>
    dplyr::left_join(dplyr::count(corpus_ext,Source,name="Examinees"),by="Source") |>
    dplyr::left_join(dplyr::count(data_ext,Source,name="Retenues"),by="Source") |>
    dplyr::mutate(
      Examinees=tidyr::replace_na(Examinees,0L),
      Retenues=tidyr::replace_na(Retenues,0L),
      Taux=ifelse(Examinees>0,100*Retenues/Examinees,NA_real_)
    )
}

p_sources_ext <- function() {
  q <- source_summary_ext()
  ggplot(q,aes(reorder(Source,Retenues),Retenues,fill=Source)) +
    geom_col(width=.65,show.legend=FALSE) +
    geom_text(aes(label=paste0(Retenues," / ",Examinees)),
              hjust=-.10,size=3.8) +
    coord_flip() +
    scale_y_continuous(expand=expansion(mult=c(0,.35))) +
    scale_fill_manual(values=c("Python.org"="#285B9F","RemoteOK"="#258D8A",
      "Remotive"="#E0A52C","Arbeitnow"="#516F9C","We Work Remotely"="#72B4C7")) +
    labs(title="Offres retenues par source",
         subtitle="Étiquette : retenues / examinées — corpus global",
         x=NULL,y="Offres retenues") + theme_ext
}

p_source_metier_ext <- function() {
  q <- dplyr::count(data_ext,Source,Categorie,name="Offres") |>
    dplyr::group_by(Source) |>
    dplyr::mutate(Taux=100*Offres/sum(Offres)) |>
    dplyr::ungroup()
  ggplot(q,aes(Source,Taux,fill=Categorie)) +
    geom_col(width=.7) + coord_flip() +
    scale_y_continuous(breaks=seq(0,100,25),labels=function(z)paste0(z,"%")) +
    labs(title="Spécialisations selon la source",
         subtitle="Répartition parmi les offres retenues de chaque source",
         x=NULL,y=NULL,fill="Métier") +
    theme_ext + theme(legend.position="bottom")
}

print(source_summary_ext())
print(p_sources_ext())
print(p_source_metier_ext())
ggsave("figures_extension/comparaison_sources.pdf",p_sources_ext(),width=10,height=6)
ggsave("figures_extension/metiers_par_source.pdf",p_source_metier_ext(),width=11,height=6)


# 7. APPLICATION R SHINY : visualisation interactive des résultats réels.
# ==================================================
# APPLICATION R SHINY : INTERFACE
# ==================================================

ui_ext <- fluidPage(
  
  tags$head(
    tags$style(HTML("
      body {
        background: #F0F3F8;
        color: #151B4C;
      }
      .well, .panelbox {
        background: white;
        border: none;
        border-radius: 8px;
        padding: 18px;
      }
      .kpi {
        background: white;
        padding: 18px;
        border-left: 5px solid #285B9F;
        font-size: 20px;
        margin-bottom: 15px;
      }
    "))
  ),
  
  titlePanel("Observatoire Data & IA"),
  
  sidebarLayout(
    
    sidebarPanel(
      selectInput(
        "src", "Source",
        c("Toutes", sort(unique(data_ext$Source)))
      ),
      
      selectInput(
        "cat", "Spécialisation",
        c("Toutes", sort(unique(data_ext$Categorie)))
      ),
      
      downloadButton("export", "Exporter les figures"),
      textOutput("collecte")
    ),
    
    mainPanel(
      
      fluidRow(
        column(4, div(class = "kpi", textOutput("n"))),
        column(4, div(class = "kpi", textOutput("python"))),
        column(4, div(class = "kpi", textOutput("ia")))
      ),
      
      tabsetPanel(
        
        tabPanel(
          "Vue d'ensemble",
          fluidRow(
            column(6, plotOutput("skills")),
            column(6, plotOutput("cats"))
          )
        ),
        
        tabPanel(
          "Text Mining",
          plotOutput("words"),
          plotOutput("co"),
          plotOutput("tfidf", height = "680px")
        ),

        tabPanel(
          "Compétences avancées",
          plotOutput("soft_skills", height = "450px"),
          plotOutput("heat_metiers", height = "450px"),
          plotOutput("reseau_skills", height = "590px")
        ),
        
        tabPanel(
          "Sources",
          tags$p("Comparaison du corpus global, indépendamment des filtres. Une valeur nulle peut refléter un flux vide ou inaccessible."),
          DT::DTOutput("sources_table"),
          plotOutput("sources_plot", height="390px"),
          plotOutput("source_metier", height="420px")
        ),
        tabPanel(
          "Offres",
          DT::DTOutput("offres")
        )
      )
    )
  )
)

# ==================================================
# APPLICATION R SHINY : SERVEUR
# ==================================================

server_ext <- function(input, output, session) {
  
  # 1. Filtrage dynamique
  
  d <- reactive({
    
    x <- data_ext
    
    if (!is.null(input$src) && input$src != "Toutes") {
      x <- dplyr::filter(x, Source == input$src)
    }
    
    if (!is.null(input$cat) && input$cat != "Toutes") {
      x <- dplyr::filter(x, Categorie == input$cat)
    }
    
    return(x)
  })
  
  # 2. Validation des données : CORRECTION PRINCIPALE
  
  present <- reactive({
    
    x <- d()
    
    shiny::validate(
      shiny::need(
        nrow(x) > 0,
        "Aucune offre pour ces filtres."
      )
    )
    
    return(x)
  })
  
  # 3. Indicateurs KPI
  
  output$collecte <- renderText({
    paste(
      nrow(data_ext),
      "retenues sur",
      nrow(corpus_ext),
      "examinées"
    )
  })
  
  output$n <- renderText({
    paste(nrow(d()), "offres retenues")
  })
  
  output$python <- renderText({
    
    x <- d()
    
    if (nrow(x) == 0) {
      return("Python : N/A")
    }
    
    taux <- 100 * mean(x$Python, na.rm = TRUE)
    
    if (!is.finite(taux)) {
      return("Python : N/A")
    }
    
    sprintf("Python : %.1f%%", taux)
  })
  
  output$ia <- renderText({
    paste(
      sum(d()$Categorie == "IA / ML Engineer", na.rm = TRUE),
      "IA / ML Engineer"
    )
  })
  
  # 4. Graphiques statistiques
  
  output$skills <- renderPlot({
    print(p_skill_ext(present()))
  })
  
  output$cats <- renderPlot({
    print(p_cat_ext(present()))
  })
  
  # 5. Text Mining
  
  output$words <- renderPlot({
    print(p_words_ext(present()))
  })
  
  output$co <- renderPlot({
    print(p_co_ext(present()))
  })
  
  # 5 bis. Visualisations complémentaires (filtres Shiny)
  output$soft_skills <- renderPlot({print(p_soft_ext(present()))})
  output$heat_metiers <- renderPlot({print(p_heat_metier_ext(present()))})
  output$reseau_skills <- renderPlot({print(p_reseau_ext(present()))})
  output$tfidf <- renderPlot({print(p_tfidf_ext(present()))})

  # 5 ter. Couverture et comparaison des plateformes (corpus global)
  output$sources_table <- DT::renderDT({
    DT::datatable(source_summary_ext() |> dplyr::mutate(Taux=round(Taux,1)),
                  options=list(dom="t",pageLength=5),rownames=FALSE)
  })
  output$sources_plot <- renderPlot({print(p_sources_ext())})
  output$source_metier <- renderPlot({print(p_source_metier_ext())})

  # 6. Tableau des offres
  
  output$offres <- DT::renderDT({
    
    DT::datatable(
      d() |>
        dplyr::select(Source, Titre, Categorie, URL),
      options = list(pageLength = 10)
    )
  })
  
  # 7. Exportation PDF
  
  output$export <- downloadHandler(
    
    filename = function() {
      "figures_extension.pdf"
    },
    
    content = function(file) {
      
      x <- present()
      
      pdf(file, width = 11, height = 7)
      
      on.exit(dev.off(), add = TRUE)
      
      print(p_skill_ext(x))
      print(p_cat_ext(x))
      print(p_words_ext(x))
      print(p_co_ext(x))
      print(p_soft_ext(x))
      print(p_heat_metier_ext(x))
      print(p_reseau_ext(x))
      print(p_tfidf_ext(x))
      print(p_sources_ext())
      print(p_source_metier_ext())
    }
  )
}

# ==================================================
# LANCEMENT DE L'APPLICATION
# ==================================================

shiny::shinyApp(ui_ext, server_ext)