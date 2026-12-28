#' Generate a treatment correspondence list
#'
#' @description
#' Generates a treatment allocation list: treatment box numbers/treatment
#' assignments, according to the data management system (\code{"ennov"} or
#' \code{"redcap"}) defined in the \code{essai} object created with
#' \code{\link{init_essai}}.
#' For the Ennov system, packaging modalities defined through
#' \code{conditionnements} are also assigned to treatment boxes and included
#' in the generated TXT, Excel and PDF outputs.
#' The generated list is automatically exported in the
#' appropriate formats, depending on the selected system, and is also
#' returned as a data frame for inspection.
#'
#' @param essai List. Trial object created with \code{\link{init_essai}}.
#'   For example: \code{essai <- init_essai(...)}.
#' @param mini Integer. First treatment box number.
#' @param maxi Integer. Last treatment box number.
#' @param seed Integer. Random seed used to ensure reproducibility.
#' @param statut Character string. Status of the generated list: \code{"FINALE"} or \code{"FICTIVE"}.
#' @param version Character string. Version of the generated list. For example, \code{"v01"}.
#' @param boi_label Character string. Custom label for treatment boxes.
#'   If \code{NULL}, \code{"Boite de traitement numero xxx"} is used.
#'   Only used with the REDCap system.
#' @param col_widths Character vector. Widths of the columns in the generated PDF table.
#'   For example, \code{c("2cm", "3cm", "4cm")}. If \code{NULL}, column widths are automatically determined.
#' @param chemin Character string. Path to the output directory. If \code{NULL}, the files are written to the current
#' working directory. Use \code{tempdir()} to avoid writing to the working directory (as in the examples).
#'
#' @return A data frame containing the generated treatment allocation list.
#' The list is also exported to files:
#'   \itemize{
#'     \item A data file (\code{.txt} for Ennov or \code{.csv} for REDCap).
#'     \item A PDF document including an institutional cover page.
#'     \item An Excel file for the Ennov system only.
#'   }
#'
#' @examples
#' \donttest{
#' # Exemple simple
#' essai <- init_essai(
#'   nom_etude = "ESSAI_ABC", circuit = "ennov", k = 2,
#'   block_sizes = c(4), nb_block = c(10),
#'   arm_label = c("Placebo", "Traitement"), arm_code = c(0, 1),
#'   strat_vars = list(
#'     centre = list(codes = c(1, 2), labels = c("Centre 1", "Centre 2"))
#'   )
#' )
#'
#' df <- corresp(essai, mini = 1, maxi = 50, seed = 42,
#'               statut = "FICTIVE", version = "v01",
#'               chemin = tempdir())
#' head(df)
#'
#' # Exemple avec des conditionnements
#' essai_cond <- init_essai(
#'   nom_etude = "ESSAI_ABC_COND", circuit = "ennov", k = 2,
#'   block_sizes = c(4), nb_block = c(10),
#'   arm_label = c("Placebo", "Traitement"), arm_code = c(0, 1),
#'   strat_vars = list(
#'     centre = list(codes = c(1, 2), labels = c("Centre 1", "Centre 2"))
#'   ),
#'   conditionnements = list(
#'     "1" = data.frame(
#'       code = c(10, 20),
#'       label = c("Boite de 10", "Boite de 20"),
#'       n = c(10, 15),
#'       stringsAsFactors = FALSE
#'     ),
#'     "2" = data.frame(
#'       code = c(10, 20),
#'       label = c("Boite de 10", "Boite de 20"),
#'       n = c(12, 13),
#'       stringsAsFactors = FALSE
#'     )
#'   )
#' )
#' df_cond <- corresp(
#'   essai_cond,
#'   mini = 1,
#'   maxi = 50,
#'   seed = 42,
#'   statut = "FICTIVE",
#'   version = "v01",
#'   chemin = tempdir()
#' )
#' head(df_cond)
#' }
#'
#' @importFrom utils write.csv write.table
#' @importFrom rmarkdown render
#'
#' @export

corresp <- function(essai, mini, maxi, seed, statut, version,
                    boi_label  = NULL,
                    col_widths = NULL,
                    chemin     = NULL) {

  # --- Verification de l'objet essai ---
  if (!is.list(essai) || is.null(essai$circuit)) {
    stop(
      "'essai' doit etre un objet cree par init_essai().\n",
      "Exemple : essai <- init_essai(...) puis corresp(essai, mini = 1, maxi = 50, ...)"
    )
  }

  circuit   <- essai$circuit
  nom_etude <- essai$nom_etude
  arm_label <- essai$arm_label
  arm_code  <- essai$arm_code

  if (is.null(chemin)) chemin <- getwd()

  # --- Verifications ---
  if (!is.numeric(mini) || mini != round(mini) || mini <= 0)
    stop("'mini' doit etre un entier strictement positif.")

  if (!is.numeric(maxi) || maxi != round(maxi) || maxi <= 0)
    stop("'maxi' doit etre un entier strictement positif.")

  if (maxi <= mini)
    stop("'maxi' doit etre strictement superieur a 'mini'.")

  if (!is.numeric(seed) || seed != round(seed))
    stop("'seed' doit etre un entier.")

  if (!statut %in% c("FINALE", "FICTIVE"))
    stop("'statut' doit etre 'FINALE' ou 'FICTIVE'.")

  if (!dir.exists(chemin))
    stop("Le chemin specifie n'existe pas.")

  if (!is.null(boi_label) && !is.character(boi_label))
    stop("'boi_label' doit etre une chaine de caracteres.")

  if (!is.null(col_widths) && !is.character(col_widths))
    stop("'col_widths' doit etre un vecteur de caracteres. Ex : c('2cm', '3cm').")

  # --- Generation selon le circuit ---
  df <- if (circuit == "ennov") {
    .corresp_ennov(essai, mini, maxi, seed)
  } else {
    .corresp_redcap(essai, mini, maxi, seed, boi_label)
  }

  message("\u2714 Liste de correspondance g\u00E9n\u00E9r\u00E9e \u2014 ", nrow(df), " boites.")

  # --- Nom de base des fichiers ---
  ext      <- if (circuit == "redcap") "csv" else "txt"
  date_str <- format(Sys.Date(), "%Y%m%d")
  nom_base <- paste0(nom_etude, " - Liste de correspondance ",
                     statut, " - ", version, " - ", date_str)

  # --- Export donnees (TXT ou CSV) ---
  nom_data <- file.path(chemin, paste0(nom_base, ".", ext))

  if (circuit == "redcap") {
    df_csv <- df[, c("rdboi", "rdboi_lib")]
    names(df_csv) <- c("rdboi", "rdboi_lib")

    # BOM UTF-8 ecrit en mode binaire (writeChar sur connexion texte n'est
    # pas fiable pour ecrire une sequence d'octets precise comme le BOM)
    con_bin <- file(nom_data, open = "wb")
    writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con_bin)
    close(con_bin)

    # Contenu CSV ajoute ensuite, via une connexion texte en UTF-8
    con_txt <- file(nom_data, open = "a", encoding = "UTF-8")
    write.csv(df_csv, file = con_txt, row.names = FALSE, quote = FALSE)
    close(con_txt)
  } else {

    cols_txt <- c("rdboi", "rdgrp")

    if (!is.null(essai$conditionnements)) {
      cols_txt <- c(cols_txt, "rdcond")}

    write.table(
      df[, cols_txt, drop = FALSE],
      file = nom_data,
      row.names = FALSE,
      col.names = FALSE,
      sep = ";",
      quote = FALSE
    )
  }


  # --- Export PDF ---
  nom_pdf <- paste0(nom_base, ".pdf")
  .export_pdf(essai, df, nom_pdf, chemin,
              type_doc   = "correspondance",
              version_doc = version,
              col_widths = col_widths)

  # --- Export XLS (ENNOV uniquement) ---
  nom_xls <- NULL
  if (circuit == "ennov") {
    nom_xls <- file.path(chemin, paste0(nom_base, ".xlsx"))
    .export_corresp_xls(df, nom_xls, arm_label, arm_code)
  }

  message("\u2714 Fichiers export\u00E9s :")
  message("  ", nom_data)
  message("  ", file.path(chemin, nom_pdf))
  if (!is.null(nom_xls)) message("  ", nom_xls)

  invisible(df)
}
