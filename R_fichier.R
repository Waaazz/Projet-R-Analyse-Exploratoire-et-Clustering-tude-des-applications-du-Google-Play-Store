# INPORTATION DE JEUX DE DONNER
# Charger les données depuis le fichier CSV avec un séparateur de tabulation
google <- read.csv("google.csv", sep = "t", header = TRUE)

# Afficher les premières lignes du fichier chargé pour une vérification initiale
head(google)


# Charger les bibliothèques nécessaires

library(tidyr)# Pour la manipulation des données, en particulier la séparation des colonnes
library(stringr)# Pour le nettoyage des chaînes de caractères
library(dplyr)

# Étape 1: Séparation de la colonne fusionnée en plusieurs colonnes distinctes
# Le fichier CSV initial a mal été importé, ce qui a fusionné toutes les colonnes en une seule.
# Nous utilisons la fonction 'separate' pour diviser cette colonne en plusieurs colonnes individuelles,

# en utilisant la tabulation ('\t') comme séparateur.
google_clean <- google %>%
  separate(col = "App.Category.Rating.Reviews.Installs.Type.Price.Content.Rating.Last.Updated.Size_recode..............", 
           into = c("App", "Category", "Rating", "Reviews", "Installs", "Type", "Price", "Content.Rating", "Last.Updated", "Size_recode"), 
           sep = "\\t")



# Afficher les premières lignes des données nettoyées pour vérifier la bonne séparation des colonnes
head(google_clean)

# Étape 2: Nettoyage de la colonne 'Size_recode'
# La colonne 'Size_recode' contient des informations parasites telles que des points-virgules et des textes.

# Nous utilisons la fonction 'str_extract' pour ne conserver que les chiffres ou nombres décimaux présents dans la colonne.
google_clean <- google_clean %>%
  mutate(Size_recode = str_extract(Size_recode, "\\d+\\.?\\d*"))
# Afficher les premières lignes de la colonne 'Size_recode' nettoyée pour une vérification finale
head(google_clean$Size_recode)

#### ANALYSE DESCRIPTIVE

# Convertir les colonnes nécessaires en facteurs ou numériques

# La colonne 'Type' est convertie en facteur pour représenter les différents types d'applications (Gratuit/Payant)
google_clean$Type <- as.factor(google_clean$Type)
# La colonne 'Category' est convertie en facteur pour représenter les différentes catégories d'applications
google_clean$Category <- as.factor(google_clean$Category)
# La colonne 'Rating' est convertie en numérique pour permettre des opérations mathématiques (moyenne, etc.)
google_clean$Rating <- as.numeric(google_clean$Rating)
# La colonne 'Reviews' est convertie en numérique pour permettre des analyses statistiques sur le nombre de critiques
google_clean$Reviews <- as.numeric(google_clean$Reviews)
# La colonne 'Installs' est nettoyée en supprimant tous les caractères non numériques (comme les symboles "+") et est convertie en numérique
google_clean$Installs <- as.numeric(gsub("[^0-9]", "", google_clean$Installs))
# La colonne 'Price' est nettoyée en supprimant le symbole "$" et est convertie en numérique pour permettre l'analyse des prix
google_clean$Price <- as.numeric(gsub("\\$", "", google_clean$Price))
# Vérifier la structure des données après conversion
# Cette commande permet de voir les types de données de chaque colonne et de s'assurer que les conversions ont été effectuées correctement
str(google_clean)

# Representation  graphique

# Charger la bibliothèque ggplot2 pour les visualisations graphiques
library(ggplot2)

# Créer un graphique de barres montrant la distribution des types d'applications (Gratuit/Payant)
ggplot(google_clean, aes(x=Type, fill=Type)) + 
  geom_bar() + 
  labs(title="Distribution des Types d'Applications", x="Type d'Application", y="Nombre d'Applications")

# Créer un graphique de barres montrant la distribution des catégories d'applications, avec une différenciation par type (Gratuit/Payant)
ggplot(google_clean, aes(x=Category, fill=Type)) + 
  geom_bar(position="fill") + 
  labs(title="Distribution des Catégories d'Applications", x="Catégorie", y="Proportion") + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) # Rotation du texte des axes pour une meilleure lisibilité

# Créer un graphique en boîte pour comparer les notes moyennes (Ratings) des applications payantes et gratuites
ggplot(google_clean, aes(x=Type, y=Rating, fill=Type)) + 
  geom_boxplot() + 
  labs(title="Comparaison des Notes des Applications Payantes et Gratuites", x="Type d'Application", y="Note")

# Créer un graphique en boîte pour analyser la distribution du nombre de critiques (Reviews) en fonction du type d'application
ggplot(google_clean, aes(x=Type, y=Reviews, fill=Type)) + 
  geom_boxplot() + 
  labs(title="Nombre de Critiques par Type d'Application", x="Type d'Application", y="Nombre de Critiques")

"Le graphique que nous avons généré montre le nombre de critiques (Reviews) en 
      fonction du type d'application (Type). Cependant, nous remarquez que les boîtes 
      ne s'affichent pas, ce qui signifie que les points de données sont 
      principalement visualisés sous forme de points individuels (outliers) au lieu de boîtes.

      Présence de valeurs extrêmes (outliers) : Le nombre de critiques pour les 
      applications gratuites varie énormément, la majorité des données sont 
      concentrées près de 0, avec quelques valeurs extrêmement élevées 
      (plusieurs millions). Cela étire la distribution de manière significative, 
      rendant les boîtes invisibles ou très petites."

"Utilisation d'une échelle logarithmique :
      Vous utilisons une échelle logarithmique pour mieux visualiser 
      la distribution des critiques, car cela réduit l'effet des valeurs 
      extrêmes et permet de voir la forme de la distribution pour les applications 
      avec moins de critiques."
# Utilisation d'une échelle logarithmique
ggplot(google_clean, aes(x=Type, y=Reviews, fill=Type)) + 
  geom_boxplot() + 
  scale_y_log10() + 
  labs(title="Nombre de Critiques par Type d'Application (Échelle Logarithmique)", 
       x="Type d'Application", y="Nombre de Critiques (Log)")

"le graphique montre que les applications gratuites ont tendance à 
            recevoir plus de critiques, avec une plus grande variabilité, 
            tandis que les applications payantes ont une distribution de 
            critiques plus concentrée, mais avec quelques valeurs extrêmes."


# Créer un graphique en boîte pour analyser la distribution du nombre d'installations en fonction du type d'application
ggplot(google_clean, aes(x=Type, y=Installs, fill=Type)) + 
  geom_boxplot() + 
  labs(title="Nombre d'Installations par Type d'Application", x="Type d'Application", y="Nombre d'Installations")


# Créer un histogramme pour visualiser la distribution des prix des applications payantes uniquement
ggplot(google_clean[google_clean$Type == "Paid", ], aes(x=Price)) + 
  geom_histogram(binwidth=1, fill="blue", color="black") + 
  labs(title="Distribution des Prix des Applications Payantes", x="Prix", y="Nombre d'Applications")

# Résumé statistique des données
summary_stats <- summary(google_clean)
print("Résumé statistique des données :")
print(summary_stats)


# -------------------------------------------------------------
# Analyse de Correspondance Multiple (ACM)
# Objectif : Examiner les caractéristiques des applications payantes et non payantes
# -------------------------------------------------------------

# Charger les bibliothèques nécessaires
library(FactoMineR)
library(factoextra)
# -------------------------------------------------------------
# 1. Préparation des données
# -------------------------------------------------------------

# Sélection des variables pertinentes pour l'ACM
# Les variables sélectionnées incluent les caractéristiques susceptibles d'influencer si une application est payante ou non
data_acm <- google_clean[, c("Category", "Rating", "Reviews", "Installs", "Type", "Price", "Content.Rating")]

# Convertir les variables numériques en catégories
# Cela permet de traiter ces variables comme des facteurs dans l'ACM
data_acm$Rating <- cut(data_acm$Rating, breaks = c(-Inf, 3, 4, 5), labels = c("Faible", "Moyen", "Élevé"))
data_acm$Reviews <- cut(data_acm$Reviews, breaks = c(-Inf, 1000, 10000, Inf), labels = c("Peu", "Moyen", "Beaucuop"))
data_acm$Installs <- cut(data_acm$Installs, breaks = c(-Inf, 50, 500, Inf), labels = c("Peu", "Moyen", "Beaucoup"))
data_acm$Price <- cut(data_acm$Price, breaks = c(-Inf, 0, 1, Inf), labels = c("Gratuit", "Faible", "élevé"))
data_acm$Content.Rating <- as.factor(data_acm$Content.Rating)

# Vérifier la structure des données après transformation
summary(data_acm)

# -------------------------------------------------------------
# 2. Visualisation des distributions
# -------------------------------------------------------------

# Visualiser la distribution des notes (Rating) des applications
ggplot(data_acm, aes(x = Rating)) +
  geom_bar() +
  theme_minimal() +
  ggtitle("Distribution des Notes des Applications")

# Reviews
ggplot(data_acm, aes(x = Reviews)) +
  geom_bar(fill = "#E7B800") +
  ggtitle("Distribution des Avis") +
  theme_minimal()

# Installs
ggplot(data_acm, aes(x = Installs)) +
  geom_bar(fill = "#FC4E07") +
  ggtitle("Distribution des Installations") +
  theme_minimal()

# Price
ggplot(data_acm, aes(x = Price)) +
  geom_bar(fill = "#00AFBB") +
  ggtitle("Distribution des Prix") +
  theme_minimal()

# Content.Rating
ggplot(data_acm, aes(x = Content.Rating)) +
  geom_bar(fill = "#E7B800") +
  ggtitle("Distribution des Classifications de Contenu") +
  theme_minimal()
# -------------------------------------------------------------
# 3. Réalisation de l'Analyse de Correspondance Multiple (ACM)
# -------------------------------------------------------------

# Exécuter l'ACM
# La variable 'Type' est incluse comme variable supplémentaire pour examiner sa relation avec les autres variables
acm_result <- MCA(data_acm, quali.sup = 5)
str(data_acm)
# Résumé des résultats de l'ACM pour évaluer la proportion de variance expliquée par chaque dimension
summary(acm_result)

# -------------------------------------------------------------
# 4. Visualisation des résultats de l'ACM
# -------------------------------------------------------------

# Visualisation des individus (applications) seuls
# Les individus sont colorés selon qu'ils sont payants ou gratuits
fviz_mca_ind(acm_result, 
             label = "none", # Ne pas afficher les étiquettes des individus
             habillage = data_acm$Type, # Colorier selon la variable 'Type'
             palette = c("#00AFBB", "#E7B800"), # Couleurs pour les applications gratuites et payantes
             addEllipses = TRUE, ellipse.type = "confidence",
             ggtheme = theme_minimal())

# -------------------------------------------------------------
# 5. Contribution des variables aux dimensions principales
# -------------------------------------------------------------

# Examiner la contribution des variables aux dimensions principales pour comprendre leur influence
contrib_vars <- get_mca_var(acm_result)
print("Contribution des variables aux dimensions principales :")
print(contrib_vars$contrib)

# -------------------------------------------------------------
# 6. Interprétation des résultats
# -------------------------------------------------------------

" # 1. Dimension 1 : Applications pour adultes vs Applications pour adolescents

#Catégories influentes : Mature 17+, Dating, Teen, Social.
#Interprétation : Cette dimension montre une distinction nette entre les applications destinées aux 
#adultes et celles destinées aux adolescents. Les applications pour adultes, comme les applications 
de rencontres, sont plus susceptibles d'être payantes, car elles offrent des services spécialisés qui 
justifient un modèle payant. En revanche, les applications pour adolescents, en particulier les applications
sociales, tendent à être gratuites, soutenues par la publicité ou des achats in-app, car elles cherchent à 
attirer un large public jeune.

#2. Dimension 2 : Applications pour jeunes vs Applications grand public

Catégories influentes : Teen, Everyone 10+, Game, Mature 17+.
Interprétation : Les applications populaires parmi les jeunes, comme les jeux, sont souvent gratuites pour 
maximiser les téléchargements et sont financées par des achats in-app ou des publicités. Les applications 
Mature 17+ montrent qu'il existe également des applications pour adultes qui peuvent être payantes, offrant 
un contenu ou des services plus spécifiques et personnalisés.

# Dimension 3 : Applications payantes vs Applications pour jeunes

Catégories influentes : Paid, Everyone 10+, Comics, Medical.
Interprétation : Cette dimension met en évidence la différence entre les applications payantes et celles 
destinées aux jeunes utilisateurs. Les applications payantes, comme celles dans les catégories (Comics)
ou (Medical), sont souvent spécialisées et offrent un contenu ou des fonctionnalités spécifiques qui 
justifient un coût. Les applications pour jeunes, qui doivent attirer une base d'utilisateurs plus large, 
sont généralement gratuites et financées par d'autres moyens (publicité, abonnements).

#4. Dimension 4 : Applications payantes vs Applications d'information/éducation

Catégories influentes : (Paid), (Comics), (News_and_Magazines).
Interprétation : Les applications payantes se distinguent également des applications informatives ou 
éducatives, comme celles dans les catégories (News_and_Magazines). Les utilisateurs sont souvent prêts 
à payer pour des services ou des contenus spécialisés, tandis que les applications d'information, qui 
ciblent un large public, sont souvent gratuites et monétisées par la publicité ou les abonnements.

#5. Dimension 5 : Applications pour adultes vs Applications personnalisables

Catégories influentes : (Adults only 18+), (Personalization).
Interprétation : Cette dimension montre une distinction entre les applications pour adultes, qui sont souvent 
payantes en raison du contenu exclusif qu'elles offrent, et les applications de personnalisation, qui peuvent 
être gratuites ou payantes selon le degré de personnalisation et les fonctionnalités proposées.

Conclusion générale

Les applications payantes sur le Google Play Store se distinguent principalement par leur contenu spécialisé, 
leur public cible (souvent des adultes), et les services qu'elles offrent. Ces applications justifient un 
coût par leur capacité à offrir des fonctionnalités uniques ou un contenu de haute qualité qui répond à 
des besoins spécifiques.
En revanche, les applications gratuites sont souvent destinées à un public plus jeune ou grand public, 
cherchant à maximiser l'engagement et le nombre d'utilisateurs. Elles se financent généralement par la 
publicité, les achats in-app, ou les abonnements pour des fonctionnalités avancées. Ces applications 
doivent attirer une large base d'utilisateurs et optent donc pour un modèle gratuit pour encourager les 
téléchargements et l'utilisation régulière. "


# Charger les bibliothèques nécessaires
library(dplyr)       # Pour la manipulation des données
library(cluster)     # Pour l'algorithme k-means et autres fonctions de clustering
library(reshape2)

# Étape 1 : Préparation des données pour le clustering

data_clustering <- data_acm

# Nous devons convertir les variables catégorielles en numériques
data_clustering <- data_acm %>%
  mutate(across(where(is.factor), as.numeric))
str(data_clustering )

# Convertir les variables catégorielles en facteurs
data_clustering <- data_clustering %>%
  mutate(across(where(is.character), as.factor))

# Convertir les facteurs en numériques
data_clustering <- data_clustering %>%
  mutate(across(where(is.factor), as.numeric))


# Normaliser les données pour le clustering (optionnel mais recommandé)
# La normalisation est utile pour éviter qu'une variable avec une grande échelle ne domine le clustering
data_clustering <- scale(data_clustering)


# Étape 2 : Détermination du nombre optimal de clusters

# Utilisation de la méthode du coude pour déterminer le nombre de clusters optimal
fviz_nbclust(data_clustering, kmeans, method = "wss") +
  labs(title="Détermination du Nombre Optimal de Clusters")

# Étape 3 : Application de l'algorithme de clustering k-means
# On suppose que le nombre optimal de clusters est 3 (par exemple)
set.seed(123)  # Pour la reproductibilité
kmeans_result <- kmeans(data_clustering, centers = 3, nstart = 25)

# Afficher les résultats du clustering
print(kmeans_result)

# Ajouter les clusters aux données d'origine
data$cluster <- as.factor(kmeans_result$cluster)

# Étape 4 : Visualisation des clusters
# Visualisation des clusters dans un espace de 2 dimensions
fviz_cluster(kmeans_result, data = data_clustering, geom = "point") +
  labs(title = "Visualisation des Clusters Formés")

# Étape 5 : Analyse des centroïdes
# Obtenir les centroïdes des clusters
centroids <- kmeans_result$centers
print(centroids)


# Convertir les valeurs en pourcentages pour une meilleure comparaison
centroids_normalized <- apply(centroids, 2, function(x) (x - min(x)) / (max(x) - min(x)))
centroids_df <- as.data.frame(centroids_normalized)
centroids_df$cluster <- factor(1:nrow(centroids_df))

# Mélanger les données
centroids_melt <- melt(centroids_df, id.vars = "cluster")

# Visualiser avec un barplot
ggplot(centroids_melt, aes(x = variable, y = value, fill = factor(cluster))) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Comparaison des Centroïdes des Clusters",
       x = "Variable",
       y = "Valeur Moyenne") +
  theme_minimal()

# comparaison des prix par cluster
ggplot(data_acm, aes(x = factor(kmeans_result$cluster), y = Price, fill = factor(kmeans_result$cluster))) +
  geom_boxplot() +
  labs(title = "Comparaison des Prix par Cluster",
       x = "Cluster",
       y = "Prix") +
  theme_minimal()

# Interprétation des centroïdes
# Les valeurs des centroïdes pour chaque variable peuvent aider à caractériser les clusters
# Plus la valeur d'un centroïde est élevée pour une variable, plus cette variable est représentée dans ce cluster

# Étape 6 : Visualisation des centroïdes
# Visualiser les centroïdes sous forme de heatmap pour une interprétation plus claire
if (!requireNamespace("pheatmap", quietly = TRUE)) {
  install.packages("pheatmap")
}
library(pheatmap)

# Créer la heatmap des centroïdes
pheatmap(centroids, 
         cluster_cols = FALSE, 
         main = "Heatmap des Centroïdes des Clusters",
         display_numbers = TRUE)

# Étape 7 : Analyse et Conclusion
# Comparer les centroïdes entre les clusters pour identifier des patterns.
# Par exemple, si le cluster 1 a une valeur plus faible pour 'Price', cela peut indiquer qu'il représente les applications gratuites.
# Un cluster avec une valeur élevée pour 'Price' et 'Type' pourrait représenter les applications payantes.
# Enfin, un cluster avec des valeurs mixtes pourrait représenter des applications hybrides (avec options payantes et gratuites).

# Étape 4 : Visualisation des clusters
fviz_cluster(kmeans_result, data = data_clustering, 
             geom = "point", ellipse.type = "convex", 
             ggtheme = theme_minimal()) +
  labs(title = "Visualisation des Clusters Formés")

## inerpretation

" Graphique de comparaison des prix par cluster

Interprétation : Ce graphique montre la répartition des prix des applications selon les clusters. Chaque boîte représente 
la dispersion des prix pour un cluster spécifique.
Cluster 1 (Rouge) : Ce cluster  a des applications principalement (gratuites) avec peu de variation dans le prix.
Cluster 2 (Vert) : Ce cluster a des applications avec des prix plus (élevés), indiquant qu'il pourrait représenter 
les applications payantes.
Cluster 3 (Bleu) : Les applications de ce cluster ont des prix intermédiaires, suggérant la présence d'applications à 
faible coût ou d'applications freemium (avec des achats intégrés).

2. Graphique de comparaison des centroïdes des clusters
Interprétation : Ce graphique en barres représente la valeur moyenne des variables pour chaque cluster.
Catégorie : Le cluster 2 (vert) a une valeur moyenne plus élevée pour la catégorie, ce qui pourrait indiquer qu'il contient 
des applications de catégories spécifiques plus populaires ou coûteuses.
Type : Si la variable (Type) représente si l'application est payante ou non, une valeur élevée dans certains clusters 
pourrait indiquer une prévalence d'applications payantes.
Prix : Le cluster 2 semble avoir une moyenne de prix plus élevée, ce qui corrobore avec le graphique précédent où ce cluster 
était associé à des applications payantes.

3. Heatmap des centroïdes des clusters
Interprétation : La heatmap montre les valeurs des centroïdes pour chaque variable, ce qui permet de visualiser les différences 
entre les clusters de manière plus claire.
Cluster 2 a une valeur de (Category) beaucoup plus élevée, suggérant qu'il contient des applications appartenant à des 
catégories plus coûteuses ou avec des utilisateurs plus enclins à payer.
Prix : La couleur plus intense dans le cluster 2 (vert clair à rouge) pour (Price) indique qu'il y a un pourcentage 
élevé d'applications payantes ou de plus grande valeur.
Type et autres variables : D'autres variables, comme le(Rating) et (Reviews), semblent uniformes entre les clusters, 
ce qui peut indiquer qu'elles ne sont pas des indicateurs significatifs pour différencier les applications payantes et 
non payantes.

Conclusion Générale :
Cluster 1 semble représenter les applications gratuites ou à très faible coût.
Cluster 2 est probablement constitué d'applications payantes, caractérisées par des valeurs plus élevées pour (Price) et 
peut-être d'autres variables liées à la monétisation.
Cluster 3 pourrait représenter une catégorie mixte ou intermédiaire d'applications, potentiellement des applications freemium.
