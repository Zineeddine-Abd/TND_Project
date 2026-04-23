# =====================================================
# CODE R - CHARGEMENT ET PRETRAITEMENT DES DONNEES
# Projet TND 2026 - Universite Paris Cite
# =====================================================
 
# 1. CHARGEMENT
villes_raw <- read.table("villes.txt",
                      	header  	= TRUE,
                      	sep     	= "\t",
                      	dec     	= ".",
                      	na.strings  = c("", "NA"),
                      	stringsAsFactors = FALSE)
 
# 2. FILTRAGE : annee 1994 uniquement (annee == 2)
villes94 <- villes_raw[villes_raw$annee == 2, ]
 
# 3. VARIABLES ACTIVES (12 salaires)
vars_actives <- c("instit","chauffeur","meca","man","tourneur",
                  "cuisinier","chefserv","inge","banque",
                  "secr","vendeuse","ouvriere")
 
# 4. SELECTION DES LIGNES COMPLETES (suppression NA)
data_actif <- villes94[, c("ville", "region", vars_actives)]
data_actif <- data_actif[complete.cases(data_actif[, vars_actives]), ]
rownames(data_actif) <- data_actif$ville
 
# 5. MATRICE DES VARIABLES ACTIVES
X <- data_actif[, vars_actives]X
 
cat("Dimensions:", nrow(data_actif), "villes x", ncol(X), "variables\n")
cat("Villes conservees:", paste(rownames(data_actif)[1:5], collapse=", "), "...\n")

#--------------------------------------------------------------------

# Figure 1 : Boxplots comparatifs des 12 variables salariales
# But : visualiser la distribution et la dispersion de chaque variable
#   	identifier les outliers et comparer les niveaux de salaires
 
labels_vars <- c("Instituteur","Chauffeur","Mecanicien","Manoeuvre","Tourneur",
                 "Cuisinier","Chef serv.","Ingenieur","Banque",
             	"Secretaire","Vendeuse","Ouvriere")
 
png("g1_boxplots.png", width=1200, height=550, res=120)
par(mar=c(5, 9, 3, 2))
boxplot(X,
    	horizontal  = TRUE,
    	las     	= 1,
    	names   	= labels_vars,
    	col     	= colorRampPalette(c("#BDD7EE","#2E75B6"))(12),
    	border  	= "#1F3864",
    	main    	= "Distribution des 12 salaires annuels - 51 villes (1994)",
    	xlab    	= "Salaire annuel (USD)",
    	cex.axis	= 0.75,
    	cex.main	= 0.95)
# Ligne de moyenne globale
abline(v	= mean(unlist(X), na.rm = TRUE),
   	col  = "#C55A11",
   	lty  = 2,
   	lwd  = 2)
legend("topright",
   	legend = "Moyenne globale",
   	col    = "#C55A11",
   	lty    = 2,
   	bty	= "n",
   	cex	= 0.8)
dev.off()

#--------------------------------------------------------------------

# Figure 2 : Histogrammes avec courbe de densité superposée
# But : visualiser la forme des distributions (asymétrie, mode)
#   	confirmer la non-normalité et justifier l'ACP normée
 
vars_sel <- c("instit", "chefserv", "man", "ouvriere")
labs_sel  <- c("Instituteur", "Chef de service", "Manoeuvre", "Ouvriere textile")
 
png("g2_histos.png", width=1100, height=750, res=120)
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
 
for (i in seq_along(vars_sel)) {
  v <- vars_sel[i]
  h <- hist(X[, v],
            breaks  = 10,
            col 	= "#BDD7EE",
            border  = "white",
            main	= labs_sel[i],
            xlab	= "Salaire (USD)",
            ylab	= "Frequence",
            freq	= TRUE,
        	cex.main = 0.92)
  # Superposer la courbe de densité (mise à l'échelle des fréquences)
  bw <- diff(h$breaks)[1]
  d  <- density(X[, v], na.rm = TRUE)
  lines(d$x, d$y * nrow(X) * bw, col = "#C55A11", lwd = 2)
  # Ligne de la moyenne
  abline(v   = mean(X[, v], na.rm = TRUE),
     	col = "#1F3864", lty = 2, lwd = 1.5)
  legend("topright",
     	legend = c("Densite", "Moyenne"),
         col	= c("#C55A11", "#1F3864"),
         lty	= c(1, 2),
         bty	= "n",
         cex	= 0.65)
}
par(mfrow = c(1, 1))
dev.off()

# -----------------------------------------------------------------------

# Figure 3 : Heatmap de la matrice de corrélation de Pearson
# But : visualiser les relations entre variables, identifier les groupes
#   	de variables corrélées et anticiper la structure factorielle ACP
 
labels_vars <- c("Instituteur","Chauffeur","Mec.","Manoeuvre","Tourneur",
                 "Cuisinier","Chef serv.","Ingenieur","Banque",
                 "Secretaire","Vendeuse","Ouvriere")
 
mat_cor <- cor(X, use = "complete.obs")
colnames(mat_cor) <- rownames(mat_cor) <- labels_vars
n <- nrow(mat_cor)
 
png("g3_corr.png", width=950, height=900, res=120)
par(mar = c(9, 9, 3, 2))
 
# Heatmap via image()
image(1:n, 1:n, t(mat_cor[n:1, ]),
  	col   = colorRampPalette(c("#D73027","#FFFFFF","#1A9850"))(100),
  	zlim  = c(-1, 1),
  	axes  = FALSE,
  	main  = "Matrice de correlation (Pearson) - 12 variables salariales")
 
axis(1, at = 1:n, labels = labels_vars, las = 2, cex.axis = 0.65)
axis(2, at = n:1, labels = labels_vars, las = 1, cex.axis = 0.65)
 
# Afficher les valeurs numériques dans chaque cellule
for (i in 1:n) {
  for (j in 1:n) {
	val 	<- round(mat_cor[n + 1 - j, i], 2)
	col_txt <- ifelse(abs(val) > 0.7, "white", "black")
	text(i, j, val,
         cex  = 0.50,
         col  = col_txt,
     	font = ifelse(abs(val) > 0.9, 2, 1))
  }
}
box()
dev.off()

# --------------------------------------------------------------------

# Figure 4 : Scree plot (valeurs propres) + courbe de variance cumulée
# But : choisir le nombre d'axes ACP à retenir
#   	appliquer le critère de Kaiser (lambda > 1) et la méthode du coude
 
acp 	<- prcomp(X, scale. = TRUE, center = TRUE)
lambda  <- acp$sdev^2
pct_var <- lambda / sum(lambda) * 100
cum_var <- cumsum(pct_var)
 
png("g4_scree.png", width=1000, height=480, res=120)
par(mfrow = c(1, 2), mar = c(5, 4, 3, 2))
 
# --- Scree plot ---
bp <- barplot(lambda,
              names.arg = paste0("Axe
", 1:12),
          	main  	= "Valeurs propres (Scree Plot)",
          	ylab      = "Valeur propre",
              col   	= ifelse(lambda >= 1, "#2E75B6", "#BDD7EE"),
              border	= "white",
          	las   	= 1,
          	cex.names = 0.65,
          	cex.main  = 0.90)
# Critère de Kaiser
abline(h = 1, col = "#C55A11", lty = 2, lwd = 2)
text(bp[1], lambda[1] + 0.3,
     paste0(round(pct_var[1], 1), "%"), cex = 0.72, font = 2, col = "#1F3864")
text(bp[2], lambda[2] + 0.15,
     paste0(round(pct_var[2], 1), "%"), cex = 0.72, col = "#1F3864")
legend("topright", legend = "Critere Kaiser (lambda=1)",
   	col = "#C55A11", lty = 2, bty = "n", cex = 0.72)
 
# --- Variance cumulée ---
plot(1:12, cum_var,
 	type  = "b", pch = 19, col = "#1F3864", lwd = 2, cex = 0.9,
 	main  = "Variance cumulee expliquee",
 	xlab  = "Nombre d'axes",
 	ylab  = "Variance cumulee (%)",
 	ylim  = c(0, 105),
 	cex.main = 0.90)
abline(h = c(80, 90, 95),
   	col = c("#F4A623", "#E74C3C", "#8B0000"), lty = 2, lwd = 1.2)
points(1, cum_var[1], col = "#C55A11", pch = 19, cex = 1.8)
points(2, cum_var[2], col = "#2E75B6", pch = 19, cex = 1.8)
text(1.4, cum_var[1] - 6, paste0(round(cum_var[1], 1), "%"),
 	cex = 0.72, col = "#C55A11", font = 2)
text(2.4, cum_var[2] - 6, paste0(round(cum_var[2], 1), "%"),
 	cex = 0.72, col = "#2E75B6", font = 2)
legend("bottomright",
   	legend = c("80%", "90%", "95%"),
   	col	= c("#F4A623","#E74C3C","#8B0000"),
   	lty	= 2, bty = "n", cex = 0.70)
par(mfrow = c(1, 1))
dev.off()

# --------------------------------------------------------------------

# Figure 5 : Cercle de corrélation des variables sur les axes 1 et 2
# But : interpréter les axes factoriels — identifier les variables
#   	contribuant positivement/négativement à chaque axe
# Note : on utilise cor() entre variables originales et scores ACP
#    	pour obtenir les coordonnées des variables sur le cercle
 
labels_vars <- c("Instituteur","Chauffeur","Mec.","Manoeuvre","Tourneur",
                 "Cuisinier","Chef serv.","Ingenieur","Banque",
                 "Secretaire","Vendeuse","Ouvriere")
 
acp    	<- prcomp(X, scale. = TRUE, center = TRUE)
pct_var	<- acp$sdev^2 / sum(acp$sdev^2) * 100
scores_acp <- acp$x
coordvar   <- cor(X, scores_acp[, 1:2])   # correlations variables-composantes
 
png("g5_cercle.png", width=800, height=800, res=120)
par(mar = c(5, 5, 3, 2))
 
plot(coordvar,
 	xlim  = c(-1.15, 1.15),
 	ylim  = c(-1.15, 1.15),
 	xlab  = paste0("Axe 1 (", round(pct_var[1], 1), "%)"),
 	ylab  = paste0("Axe 2 (", round(pct_var[2], 1), "%)"),
 	main  = "Cercle de correlation - ACP normee (Axes 1 & 2)",
 	asp   = 1,
 	pch   = 19,
 	col   = "#2E75B6",
 	cex   = 1.1,
 	cex.main = 0.92)
 
abline(h = 0, v = 0, col = "gray70", lty = 2)
 
# Tracer le cercle unitaire
theta <- seq(0, 2 * pi, length.out = 300)
lines(cos(theta), sin(theta), col = "gray50", lwd = 1.2)
 
# Flèches variables
arrows(0, 0, coordvar[, 1], coordvar[, 2],
   	col	= "#C55A11",
   	length = 0.08,
   	lwd	= 1.8)
 
# Étiquettes variables
pos_lab <- ifelse(coordvar[, 2] > 0, 3, 1)
text(coordvar[, 1], coordvar[, 2],
 	labels = labels_vars,
 	pos    = pos_lab,
 	cex    = 0.70,
 	col	= "#1F3864",
 	font   = 2)
grid(col = "gray90", lty = 3)
dev.off()

# -------------------------------------------------------------------

# Figure 6 : Nuage des individus (villes) sur le plan factoriel ACP
# But : visualiser comment les 51 villes se positionnent selon les deux
#   	premiers axes factoriels — identifier des groupes et des profils
# Chaque couleur correspond à une région géographique
 
palette_reg <- c("1"="#1F78B4","2"="#33A02C","3"="#E31A1C","4"="#FF7F00",
                 "5"="#6A3D9A","6"="#B15928","7"="#A6CEE3","8"="#B2DF8A",
                 "9"="#FB9A99","10"="#FDBF6F")
region_names <- c("1"="Eur.Nord","2"="Eur.Cent","3"="Eur.Sud","4"="Afrique",
              	"5"="Asie Est","6"="Asie SE","7"="Am.Nord","8"="Am.Sud",
                  "9"="P-Orient","10"="Eur.Est")
 
acp    	<- prcomp(X, scale. = TRUE, center = TRUE)
pct_var	<- acp$sdev^2 / sum(acp$sdev^2) * 100
scores_acp <- acp$x
reg_col	<- palette_reg[as.character(data_actif$region)]
 
png("g6_individus.png", width=1100, height=780, res=120)
par(mar = c(5, 5, 3, 2))
 
plot(scores_acp[, 1], scores_acp[, 2],
 	col  = reg_col,
 	pch  = 19,
 	cex  = 1.1,
 	xlab = paste0("Axe 1 (", round(pct_var[1], 1), "%)"),
 	ylab = paste0("Axe 2 (", round(pct_var[2], 1), "%)"),
 	main = "Projection des 51 villes - Plan factoriel ACP",
 	cex.main = 0.92)
 
abline(h = 0, v = 0, col = "gray70", lty = 2)
 
# Étiquettes des villes
text(scores_acp[, 1], scores_acp[, 2],
 	labels = rownames(data_actif),
 	pos	= 3,
 	cex	= 0.40,
 	col	= "gray20")
 
legend("topright",
   	legend = region_names,
   	col	= palette_reg,
   	pch	= 19,
   	bty	= "n",
   	cex	= 0.60,
   	ncol   = 2,
       title  = "Region")
grid(col = "gray90", lty = 3)
dev.off()

# -----------------------------------------------------------------

# Figure 7 : Dendrogramme de la Classification Ascendante Hiérarchique
# But : visualiser la hiérarchie de fusion des villes
#   	choisir le nombre de clusters par lecture du dendrogramme
#   	(couper là où les hauteurs de fusion font un "saut" important)
# Méthode : Ward D2 (minimise la variance intra-classe) — recommandée en cours
 
X_scale  <- scale(X)                       	# Centrage-réduction
dist_mat <- dist(X_scale, method = "euclidean") # Distance euclidienne
cah  	<- hclust(dist_mat, method = "ward.D2")
classes_cah <- cutree(cah, k = 4)           	# Coupe en 4 clusters
 
png("g7_dendro.png", width=1400, height=650, res=110)
par(mar = c(9, 4, 3, 2))
 
plot(cah,
 	hang  = -1,
 	cex   = 0.52,
 	main  = "Dendrogramme CAH - Methode de Ward D2",
 	xlab  = "Villes",
 	ylab  = "Hauteur de fusion (inertie de Ward)",
 	sub   = "")
 
# Trait de coupe à k=4
abline(h   = 10.94,
   	col = "#C55A11",
   	lty = 2,
   	lwd = 2)
 
# Encadrement des 4 clusters
rect.hclust(cah, k = 4,
        	border = c("#1F3864", "#C55A11", "#375623", "#8B1A1A"))
 
legend("topright",
   	legend = c("Cl.1 Salaires eleves","Cl.2 Tres eleves",
                  "Cl.3 Tres faibles","Cl.4 Intermediaires"),
   	fill   = c("#1F3864","#C55A11","#375623","#8B1A1A"),
   	bty	= "n",
   	cex	= 0.70)
dev.off()

# -------------------------------------------------------------------

# Figure 8 : Méthode du coude pour déterminer K optimal en K-means
# But : trouver le nombre de clusters K qui minimise l'inertie intra-classe
#   	sans surajuster (chercher le "coude" = point d'inflexion de la courbe)
# Principe : calculer l'inertie totale intra-classe pour k = 1 à 8
 
X_scale <- scale(X)
 
set.seed(42)  # Reproductibilité
inertie <- numeric(8)
for (k in 1:8) {
  km_tmp 	<- kmeans(X_scale, centers = k, nstart = 30)
  inertie[k] <- km_tmp$tot.withinss
}
 
png("g8_coude.png", width=700, height=480, res=120)
par(mar = c(5, 5, 3, 2))
 
plot(1:8, inertie,
 	type = "b",
 	pch  = 19,
 	col  = "#1F3864",
 	lwd  = 2.5,
 	cex  = 1.3,
 	main = "Methode du coude - Choix du K optimal",
 	xlab = "Nombre de clusters K",
 	ylab = "Inertie intra-classe totale")
 
# Mettre en évidence le K optimal
points(4, inertie[4], col = "#C55A11", pch = 19, cex = 2.5)
abline(v = 4, col = "#C55A11", lty = 2, lwd = 2)
text(4.3, inertie[4] + 12, "K = 4
(optimal)",
 	col = "#C55A11", cex = 0.85, font = 2)
grid(col = "gray90", lty = 3)
dev.off()
 
# Résumé des inerties
cat("k :", 1:8, "\n")
cat("Inertie :", round(inertie), "\n")
cat("Gain marginal :", round(-diff(inertie)), "\n")

# --------------------------------------------------------------------

# Figure 9 : Projection des clusters K-means sur le plan factoriel ACP
# But : combiner ACP et K-means pour valider la cohérence des clusters
#   	avec la structure factorielle des données
# Chaque symbole/couleur = un cluster K-means ; les positions = plan ACP
 
X_scale	<- scale(X)
set.seed(42)
km4    	<- kmeans(X_scale, centers = 4, nstart = 50, iter.max = 100)
 
acp    	<- prcomp(X, scale. = TRUE, center = TRUE)
pct_var	<- acp$sdev^2 / sum(acp$sdev^2) * 100
scores_acp <- acp$x
 
km_cols <- c("1"="#1F3864","2"="#C55A11","3"="#375623","4"="#8B1A1A")
km_pchs <- c(16, 17, 15, 18)
cols_km <- km_cols[as.character(km4$cluster)]
pchs_km <- km_pchs[km4$cluster]
 
png("g9_kmeans_acp.png", width=1100, height=780, res=120)
par(mar = c(5, 5, 3, 2))
 
plot(scores_acp[, 1], scores_acp[, 2],
 	col  = cols_km,
 	pch  = pchs_km,
 	cex  = 1.4,
 	xlab = paste0("Axe 1 (", round(pct_var[1], 1), "%)"),
 	ylab = paste0("Axe 2 (", round(pct_var[2], 1), "%)"),
 	main = "Clusters K-means (k=4) projetes sur plan factoriel ACP",
 	cex.main = 0.92)
 
abline(h = 0, v = 0, col = "gray70", lty = 2)
 
text(scores_acp[, 1], scores_acp[, 2],
 	labels = rownames(data_actif),
 	pos	= 3,
 	cex	= 0.42,
 	col	= "gray20")
 
legend("topright",
   	legend = c("Cl.1 Eleves (n=15)", "Cl.2 Tres eleves (n=4)",
                  "Cl.3 Tres faibles (n=13)", "Cl.4 Interm. (n=19)"),
   	col	= unname(km_cols),
   	pch	= km_pchs,
   	bty	= "n",
   	cex	= 0.70,
   	pt.cex = 1.2)
grid(col = "gray90", lty = 3)
dev.off()
 
# Qualité du clustering
cat("Ratio inter/total :", round(km4$betweenss / km4$totss * 100, 1), "%\n")

# ------------------------------------------------------------------

# Figure 10 : Barplot groupé des profils salariaux normalisés
# But : comparer les 4 clusters sur toutes les variables simultanément
#   	en normalisant par la moyenne globale (ratio = salaire_cluster / moy_globale)
#   	=> ratio > 1 : au-dessus de la moyenne mondiale
#      	ratio < 1 : en dessous de la moyenne mondiale
 
labels_vars <- c("Instituteur","Chauffeur","Mec.","Manoeuvre","Tourneur",
                 "Cuisinier","Chef serv.","Ingenieur","Banque",
                 "Secretaire","Vendeuse","Ouvriere")
 
X_scale   <- scale(X)
set.seed(42)
km4   	<- kmeans(X_scale, centers = 4, nstart = 50, iter.max = 100)
 
# Profils moyens par cluster
profils_km   <- aggregate(X, by = list(Cluster = km4$cluster), FUN = mean)
profils_mat  <- as.matrix(profils_km[, -1])
rownames(profils_mat) <- paste0("Cl.", 1:4)
 
# Normalisation : ratio par rapport à la moyenne globale par variable
moy_glob     <- colMeans(profils_mat)
profils_norm <- sweep(profils_mat, 2, moy_glob, "/")
 
png("g10_profils.png", width=1200, height=530, res=120)
par(mar = c(9, 5, 3, 9), xpd = TRUE)
 
bp2 <- barplot(profils_norm,
               beside	= TRUE,
               names.arg = labels_vars,
               las   	= 2,
               col   	= c("#1F3864","#C55A11","#375623","#8B1A1A"),
           	border	= "white",
           	cex.names = 0.60,
           	main  	= "Profils salariaux relatifs des 4 clusters K-means",
           	ylab  	= "Ratio au salaire moyen",
           	ylim  	= c(0, max(profils_norm) * 1.20),
           	cex.main  = 0.92)
 
# Ligne de référence (moyenne = 1)
abline(h = 1, col = "gray40", lty = 2, lwd = 1.5)
 
legend(x  	= max(bp2) + 1,
   	y  	= max(profils_norm) * 1.10,
   	legend = c("Cl.1 Eleves","Cl.2 Tres eleves","Cl.3 Faibles","Cl.4 Interm."),
   	fill   = c("#1F3864","#C55A11","#375623","#8B1A1A"),
   	bty	= "n",
   	cex	= 0.72,
   	xpd	= TRUE)
dev.off()

