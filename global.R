# ============================================================================
# CANCOR — Analyse Canonique des Corrélations
# ============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(DT)
library(MASS)
library(CCA)
library(CCP)
library(heplots)
library(dplyr)
library(tidyr)
library(rhandsontable)
library(shinyjs)

rc_defaults <- c(0.80, 0.50, 0.25, 0.15, 0.10, 0.05)


# ============================================================================
# CONVERTISSEUR: COULEUR VS HEXADÉCIMAL
# ============================================================================
hexcol <- function(x) ifelse(grepl("^#",x), x,
  apply(grDevices::col2rgb(x),2,\(v) sprintf("#%02X%02X%02X",v[1],v[2],v[3])))

# ============================================================================
# DONNÉES SYNTHÉTIQUES RÉALISTES
# ============================================================================

# ── PASEC Haïti ──────────────────────────────────────────────────────────────
generate_pasec_haiti <- function(seed=2024) {
  set.seed(seed)
  N <- 200

  # Facteurs élève/école (X)
  age        <- round(rnorm(N, mean=11.2, sd=1.8))
  age        <- pmax(7, pmin(16, age))
  redouble   <- rpois(N, lambda=0.8)
  redouble   <- pmin(redouble, 3)
  prescolaire<- rbinom(N, 1, prob=0.42)
  statut_eco <- round(rnorm(N, mean=50, sd=15))
  statut_eco <- pmax(10, pmin(90, statut_eco))
  ressources <- round(rnorm(N, mean=45, sd=12))
  ressources <- pmax(10, pmin(80, ressources))

  # Facteur latent commun (niveau général élève)
  niveau <- 0.40*scale(statut_eco) +
            0.30*scale(ressources) +
            0.25*prescolaire -
            0.20*scale(redouble) +
            rnorm(N, 0, 0.6)

  # Scores scolaires (Y) — corrélations inter-matières r ≈ 0.55-0.65
  score_fr   <- 45 + 12*niveau + rnorm(N, 0, 8)
  score_math <- 42 + 11*niveau + rnorm(N, 0, 9)
  score_eveil<- 48 + 10*niveau + rnorm(N, 0, 7)

  # Borner entre 0 et 100
  score_fr    <- pmax(0, pmin(100, round(score_fr,   1)))
  score_math  <- pmax(0, pmin(100, round(score_math, 1)))
  score_eveil <- pmax(0, pmin(100, round(score_eveil,1)))

  data.frame(
    age         = age,
    redouble    = redouble,
    prescolaire = prescolaire,
    statut_eco  = statut_eco,
    ressources  = ressources,
    score_fr    = score_fr,
    score_math  = score_math,
    score_eveil = score_eveil
  )
}

# ── DHS Haïti ────────────────────────────────────────────────────────────────
generate_dhs_haiti <- function(seed=2024) {
  set.seed(seed)
  N <- 300

  # Facteurs socioéconomiques (X)
  educ_mere  <- round(rnorm(N, mean=5.8, sd=4.2))
  educ_mere  <- pmax(0, pmin(17, educ_mere))
  richesse   <- round(rnorm(N, mean=50, sd=20))
  richesse   <- pmax(5, pmin(95, richesse))
  rural      <- rbinom(N, 1, prob=0.58)
  acces_eau  <- rbinom(N, 1,
                  prob=ifelse(rural==1, 0.35, 0.72))
  acces_soins<- rbinom(N, 1,
                  prob=pmin(0.90, 0.30 + 0.008*richesse + 0.05*(1-rural)))

  # Facteur latent commun (capital socioéconomique)
  capital <- 0.35*scale(educ_mere) +
             0.35*scale(richesse) +
             0.15*acces_eau +
             0.15*acces_soins -
             0.20*rural +
             rnorm(N, 0, 0.5)

  # Indicateurs de santé (Y)
  vaccination <- round(pmax(0, pmin(8,
    4.2 + 1.8*capital + rnorm(N, 0, 1.2))))
  nutrition   <- round(pmax(-4, pmin(3,
    -0.8 + 0.9*capital + rnorm(N, 0, 0.9))), 2)
  mortalite   <- rbinom(N, 1,
    prob=pmax(0.02, pmin(0.95,
      0.18 - 0.08*capital + rnorm(N, 0, 0.05))))

  data.frame(
    educ_mere   = educ_mere,
    richesse    = richesse,
    rural       = rural,
    acces_eau   = acces_eau,
    acces_soins = acces_soins,
    vaccination = vaccination,
    nutrition   = nutrition,
    mortalite   = mortalite
  )
}

# Générer au chargement
pasec_haiti <- generate_pasec_haiti()
dhs_haiti   <- generate_dhs_haiti()


# ============================================================================
# GÉNÉRATEUR DE DONNÉES — tous types
# ============================================================================

generate_data <- function(N, p, q,
                          type_x = "continue",   # "continue" | "dichotomique" | "dummy"
                          type_y = "continue",
                          k_x = 3,               # nb catégories si dummy X
                          k_y = 3,               # nb catégories si dummy Y
                          rc  = c(0.80, 0.50, 0.25),
                          rxx = 0.4,
                          ryy = 0.4,
                          seed = 42) {

  set.seed(seed)
  s <- min(p, q)
  rc <- rc[1:s]

  # ── Étape 1 : générer des données continues de base ──────────────────────
  # Assignation cyclique des variables aux dimensions
  dim_x <- ((0:(p-1)) %% s) + 1
  dim_y <- ((0:(q-1)) %% s) + 1

  F_mat <- matrix(rnorm(N * s), N, s)
  X_mat <- matrix(0, N, p)
  Y_mat <- matrix(0, N, q)

  for (k in 1:s) {
    Fk   <- F_mat[, k]
    Fk_y <- rc[k] * Fk + sqrt(max(1 - rc[k]^2, 0.01)) * rnorm(N)
    for (j in which(dim_x == k)) X_mat[, j] <- X_mat[, j] + 0.85 * Fk
    for (j in which(dim_y == k)) Y_mat[, j] <- Y_mat[, j] + 0.85 * Fk_y
  }

  # Bruit commun intra-ensemble
  for (j in 1:p) X_mat[, j] <- X_mat[, j] + rnorm(N, 0, sqrt(rxx)) + rnorm(N, 0, 0.5)
  for (j in 1:q) Y_mat[, j] <- Y_mat[, j] + rnorm(N, 0, sqrt(ryy)) + rnorm(N, 0, 0.5)

  X_mat <- scale(X_mat)
  Y_mat <- scale(Y_mat)

  # ── Étape 2 : transformer selon le type demandé ──────────────────────────

  # Transformer X
  X_final <- transform_vars(X_mat, type_x, k_x, "X")

  # Transformer Y
  Y_final <- transform_vars(Y_mat, type_y, k_y, "Y")

  # ── Étape 3 : assembler ──────────────────────────────────────────────────
  df <- as.data.frame(cbind(X_final$mat, Y_final$mat))

  list(
    df      = df,
    X       = X_final$mat,
    Y       = Y_final$mat,
    names_x = X_final$nms,
    names_y = Y_final$nms,
    type_x  = type_x,
    type_y  = type_y,
    p_eff   = ncol(X_final$mat),  # nb colonnes effectif (peut changer avec dummy)
    q_eff   = ncol(Y_final$mat)
  )
}

# ── Fonction de transformation ─────────────────────────────────────────────
transform_vars <- function(mat, type, k, prefix) {
  N <- nrow(mat); p <- ncol(mat)

  if (type == "continue") {
    nms <- paste0(prefix, 1:p)
    colnames(mat) <- nms
    return(list(mat=mat, nms=nms))
  }

  if (type == "dichotomique") {
    # Transformer chaque variable continue en dichotomique via seuil médian
    mat_bin <- apply(mat, 2, function(x) as.integer(x > median(x)))
    nms <- paste0(prefix, 1:p)
    colnames(mat_bin) <- nms
    return(list(mat=mat_bin, nms=nms))
  }

  if (type == "dummy") {
    # Créer UNE variable catégorielle à k niveaux par variable latente
    # puis la coder en k-1 dummy variables
    result_cols <- list()
    all_nms     <- c()
    for (j in 1:p) {
      # Discrétiser en k catégories via quantiles
      breaks <- quantile(mat[, j], probs=seq(0, 1, length.out=k+1))
      breaks[1] <- -Inf; breaks[k+1] <- Inf
      cat_j <- as.integer(cut(mat[, j], breaks=breaks, labels=FALSE))
      # Dummy coding (k-1 colonnes, référence = catégorie 1)
      for (m in 2:k) {
        col_nm <- paste0(prefix, j, "_d", m)
        result_cols[[col_nm]] <- as.integer(cat_j == m)
        all_nms <- c(all_nms, col_nm)
      }
    }
    mat_dummy <- as.matrix(as.data.frame(result_cols))
    return(list(mat=mat_dummy, nms=all_nms))
  }

  if (type == "dummy_groupe") {
    # Une seule variable catégorielle à k niveaux → k-1 dummy
    # Utile pour AFD/MANOVA : Y = appartenance groupes
    scores    <- mat[, 1]  # utiliser premier facteur latent
    breaks    <- quantile(scores, probs=seq(0, 1, length.out=k+1))
    breaks[1] <- -Inf; breaks[k+1] <- Inf
    groupe    <- as.integer(cut(scores, breaks=breaks, labels=FALSE))
    mat_dummy <- matrix(0, N, k-1)
    for (m in 2:k) mat_dummy[, m-1] <- as.integer(groupe == m)
    nms <- paste0(prefix, "_g", 2:k)
    colnames(mat_dummy) <- nms
    return(list(mat=mat_dummy, nms=nms, groupe=groupe))
  }
}

# ── Générateur tableau de contingence → dummy ──────────────────────────────
contingency_to_dummy <- function(tab) {
  # tab : matrice RxC (tableau de contingence)
  # Retourne X (R-1 dummy) et Y (C-1 dummy) pour CANCOR
  R <- nrow(tab); C <- ncol(tab)
  N <- sum(tab)

  # Reconstruire les données individuelles
  rows <- rep(1:R, rowSums(tab))
  cols <- unlist(mapply(function(r, counts) rep(1:C, counts),
                        1:R, as.data.frame(t(tab))))

  # Dummy coding
  X_dummy <- matrix(0, N, R-1)
  Y_dummy <- matrix(0, N, C-1)
  for (m in 2:R) X_dummy[, m-1] <- as.integer(rows == m)
  for (m in 2:C) Y_dummy[, m-1] <- as.integer(cols == m)

  colnames(X_dummy) <- paste0("Ligne_", 2:R)
  colnames(Y_dummy) <- paste0("Col_",   2:C)

  list(X=X_dummy, Y=Y_dummy,
       df=as.data.frame(cbind(X_dummy, Y_dummy)),
       N=N, R=R, C=C)
}

# ── Détection automatique du cas particulier ───────────────────────────────
detect_cas <- function(p_eff, q_eff, type_x, type_y) {

  # Pearson : p=1, q=1, continues
  if (p_eff == 1 && q_eff == 1 && type_x=="continue" && type_y=="continue")
    return(list(nom="Corrélation de Pearson",
                methode="cor.test(X, Y)", icon="🔗"))

  # Régression multiple : q=1, continues
  if (q_eff == 1 && type_x=="continue" && type_y=="continue")
    return(list(nom="Régression multiple",
                methode="lm(Y ~ X1 + X2 + ...)", icon="📈"))

  # Point-bisériale : p=1, q=1, X continue, Y dichotomique
  if (p_eff == 1 && q_eff == 1 && type_x=="continue" && type_y=="dichotomique")
    return(list(nom="Corrélation point-bisériale",
                methode="cor.test(X, Y_dich)", icon="🔵"))

  # Logistique : p>1, q=1, Y dichotomique
  if (q_eff == 1 && type_y=="dichotomique")
    return(list(nom="Régression logistique",
                methode="glm(Y ~ X, family=binomial)", icon="📊"))

  # AFD / MANOVA : Y = dummy groupe
  if (type_y=="dummy_groupe" && type_x=="continue")
    return(list(nom="Analyse discriminante / MANOVA",
                methode="lda(groupe ~ X) / manova(cbind(X) ~ groupe)", icon="🎯"))

  # Correspondances : dummy × dummy
  if (type_x=="dummy" && type_y=="dummy")
    return(list(nom="Analyse des correspondances (approx.)",
                methode="ca::ca(tab) ou cancor(X_dummy, Y_dummy)", icon="📋"))

  # Cas général
  return(list(nom="Corrélation canonique générale",
              methode="cancor(X, Y)", icon="⭐"))
}

# ── Couleurs ─────────────────────────────────────────────────────────────────
grp_colors <- c("#4C72B0","#DD8452","#55A868","#C44E52","#8172B2",
                "#937860","#DA8BC3","#8C8C8C","#CCB974","#64B5CD",
                "#4C72B0","#DD8452")
