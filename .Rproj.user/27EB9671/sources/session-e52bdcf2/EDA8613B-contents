#' Analyser et résumer les données de rendement agricole
#'
#' Calcule des statistiques descriptives et détecte les valeurs aberrantes
#' dans un jeu de données de rendement.
#'
#' @param rendement Vecteur numérique des rendements (t/ha)
#' @param culture Nom de la culture (caractère). Par défaut "Inconnue".
#' @param seuil_zscore Seuil Z-score pour détecter les outliers. Par défaut 2.5.
#'
#' @return Une liste contenant :
#'   \item{stats}{data.frame des statistiques descriptives}
#'   \item{outliers}{Indices et valeurs des observations aberrantes}
#'   \item{n_outliers}{Nombre d'outliers détectés}
#'
#' @examples
#' # Données de rendement blé (t/ha)
#' ble <- c(3.2, 4.1, 3.8, 4.5, 2.1, 3.9, 4.2, 8.9, 3.7, 4.0)
#' resultat <- analyser_rendement(ble, culture = "Blé tendre")
#' print(resultat$stats)
#' print(resultat$outliers)
#'
#' @export
analyser_rendement <- function(rendement, culture = "Inconnue", seuil_zscore = 2.5) {

  # Supprimer les NA pour les calculs
  rend_clean <- rendement[!is.na(rendement)]
  n_na <- sum(is.na(rendement))

  # Statistiques descriptives
  stats <- data.frame(
    Culture     = culture,
    N           = length(rend_clean),
    N_manquants = n_na,
    Moyenne     = round(mean(rend_clean), 2),
    Mediane     = round(median(rend_clean), 2),
    Ecart_type  = round(sd(rend_clean), 2),
    CV_pct      = round(sd(rend_clean) / mean(rend_clean) * 100, 1),
    Min         = round(min(rend_clean), 2),
    Max         = round(max(rend_clean), 2),
    Q1          = round(quantile(rend_clean, 0.25), 2),
    Q3          = round(quantile(rend_clean, 0.75), 2)
  )

  # Détection des outliers par Z-score
  z_scores <- abs((rend_clean - mean(rend_clean)) / sd(rend_clean))
  idx_outliers <- which(z_scores > seuil_zscore)

  outliers <- data.frame(
    indice   = idx_outliers,
    valeur   = rend_clean[idx_outliers],
    z_score  = round(z_scores[idx_outliers], 2)
  )

  return(list(
    stats     = stats,
    outliers  = outliers,
    n_outliers = nrow(outliers)
  ))
}
