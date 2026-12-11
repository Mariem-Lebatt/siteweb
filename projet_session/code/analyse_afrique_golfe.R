# Projet de recherche : Afrique et Golfe
# Source : CNUCED - IIA Navigator

# 1. Chargement des bibliothèques

library(tidyverse)
library(rvest)
# 2. Définition des pays du Golfe

pays_golfe <- c(
  "Bahrain",
  "Kuwait",
  "Oman",
  "Qatar",
  "Saudi Arabia",
  "United Arab Emirates"
)
# 3. Importation des données brutes

traites_bruts <- read_csv("data/traites_bruts.csv")



# Vérification des dimensions
dim(traites_bruts)

# 4. Nettoyage des données

traites_reconstruits <- traites_bruts %>%
  select(
    id = `No.`,
    titre = `Short title`,
    statut = Status,
    parties = Parties,
    date_signature = `Date of signature`,
    date_entree_vigueur = `Date of entry into force`,
    date_fin = `Termination date`,
    texte = Text
  )


dim(traites_reconstruits)
# 5. Transformation des dates

traites_reconstruits <- traites_reconstruits %>%
  mutate(
    date_signature = lubridate::dmy(date_signature),
    date_entree_vigueur = lubridate::dmy(date_entree_vigueur),
    date_fin = lubridate::dmy(date_fin),
    annee_signature = lubridate::year(date_signature)
  )

dim(traites_reconstruits)
traites_bruts %>%
  filter(is.na(traites_reconstruits$date_signature)) %>%
  select(`Short title`, `Date of signature`)
# 6. Correction des dates partielles

traites_reconstruits <- traites_reconstruits %>%
  mutate(
    annee_signature = if_else(
      is.na(annee_signature) &
        traites_bruts$`Date of signature` == "2015",
      2015,
      annee_signature
    )
  )

sum(is.na(traites_reconstruits$annee_signature))

# 7. Identification des pays du Golfe

traites_reconstruits <- traites_reconstruits %>%
  mutate(
    pays_golfe = str_extract(
      parties,
      str_c(pays_golfe, collapse = "|")
    )
  )

head(traites_reconstruits$pays_golfe, 10)

# Vérification des pays du Golfe

sum(is.na(traites_reconstruits$pays_golfe))

table(traites_reconstruits$pays_golfe, useNA = "ifany")

traites_reconstruits %>%
  count(pays_golfe)

# 8. Identification des pays africains

head(traites_reconstruits$parties, 10)

traites_reconstruits <- traites_reconstruits %>%
  mutate(
    pays_afrique = str_remove(parties, fixed(pays_golfe)),
    pays_afrique = str_remove(pays_afrique, "^,\\s*|,\\s*$"),
    pays_afrique = str_trim(pays_afrique)
  )

head(traites_reconstruits$pays_afrique, 10)

# Vérification des pays africains

sum(is.na(traites_reconstruits$pays_afrique))

traites_reconstruits %>%
  count(pays_afrique, sort = TRUE)


traites_reconstruits %>%
  count(pays_afrique, sort = TRUE) %>%
  print(n = Inf)
# 9. Validation finale de la base de données

dim(traites_reconstruits)

sum(is.na(traites_reconstruits$pays_afrique))

sum(traites_reconstruits$pays_afrique == "", na.rm = TRUE)

sum(duplicated(traites_reconstruits$titre))
# 10. Analyse statistique descriptive

# Période couverte par les traités

min(traites_reconstruits$annee_signature)

max(traites_reconstruits$annee_signature)

summary(traites_reconstruits$annee_signature)
# Nombre de traités signés par année

traites_par_annee <- traites_reconstruits %>%
  count(annee_signature) %>%
  arrange(annee_signature)

print(traites_par_annee, n = Inf)
# 11. Visualisation de l'évolution temporelle

ggplot(traites_par_annee,
       aes(x = annee_signature, y = n)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Évolution des traités bilatéraux d'investissement",
    subtitle = "Afrique et pays du Golfe, 1966-2025",
    x = "Année de signature",
    y = "Nombre de traités",
    caption = "Source : CNUCED, IIA Navigator"
  ) +
  theme_minimal()
# 12. Enregistrement du graphique temporel

ggsave(
  filename = "images/evolution_temporelle.png",
  plot = last_plot(),
  width = 10,
  height = 6,
  dpi = 300
)

  

# 13. Répartition des traités par pays du Golfe

traites_par_golfe <- traites_reconstruits %>%
  count(pays_golfe, sort = TRUE)

print(traites_par_golfe)

# 14. Visualisation des traités par pays du Golfe

graphique_golfe <- ggplot(traites_par_golfe,
  aes(x = reorder(pays_golfe, n), y = n)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = n), hjust = -0.2) +
  coord_flip() +
  labs(
    title = "Répartition des traités par pays du Golfe",
    subtitle = "Traités bilatéraux d'investissement avec l'Afrique",
    x = "Pays du Golfe",
    y = "Nombre de traités",
    caption = "Source : CNUCED, IIA Navigator"
  ) +
  expand_limits(y = 42) +
  theme_minimal()

print(graphique_golfe)
# 15. Enregistrement du graphique des pays du Golfe

ggsave(
  filename = "images/graphique_golfe.png",
  plot = graphique_golfe,
  width = 10,
  height = 6,
  dpi = 300
)

# 16. Exportation de la base de données nettoyée

write.csv(
  traites_reconstruits,
  "data/traites_afrique_golfe_final.csv",
  row.names = FALSE
)

# 17. Vérification de la base exportée

file.exists("data/traites_afrique_golfe_final.csv")

dim(read.csv("data/traites_afrique_golfe_final.csv"))

# 18. Répartition des traités par pays africain

traites_par_afrique <- traites_reconstruits %>%
  count(pays_afrique, sort = TRUE)

print(traites_par_afrique)

graphique_afrique <- ggplot(
  traites_par_afrique,
  aes(x = reorder(pays_afrique, n), y = n)
) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = n), hjust = -0.2) +
  coord_flip() +
  labs(
    title = "Répartition des traités par pays africain",
    x = "Pays africain",
    y = "Nombre de traités",
    caption = "Source : CNUCED – IIA Navigator"
  ) +
  expand_limits(y = max(traites_par_afrique$n) + 1) +
  theme_minimal()

print(graphique_afrique)

ggsave(
  filename = "images/graphique_afrique.png",
  plot = graphique_afrique,
  width = 10,
  height = 12,
  dpi = 300
)


# 19. Répartition selon le statut juridique

traites_par_statut <- traites_reconstruits %>%
  count(statut, sort = TRUE)

print(traites_par_statut)

graphique_statut <- ggplot(
  traites_par_statut,
  aes(x = reorder(statut, n), y = n)
) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = n), hjust = -0.2) +
  coord_flip() +
  labs(
    title = "Répartition des traités selon leur statut juridique",
    x = "Statut juridique",
    y = "Nombre de traités",
    caption = "Source : CNUCED – IIA Navigator"
  ) +
  expand_limits(y = max(traites_par_statut$n) + 5) +
  theme_minimal()

print(graphique_statut)

ggsave(
  filename = "images/graphique_statut.png",
  plot = graphique_statut,
  width = 10,
  height = 6,
  dpi = 300
)
