# Application permettant la mise à jour d'un fichier GEDCOM 
# contenant des liens des Archives départementales du Finistère

# Version 1.0 - 2026.12.31 - P.Y. Pasco


# Packages additionnels ----
library(shiny)
library(bslib)

options(shiny.maxRequestSize = 50 * 1024^2)
RDS_LOCAL <- "ref_ark.rds" # fichier contenant les correspondances avec les nouveaux liens ARK

# Contourne un bug de Chrome qui bloque les téléchargements avec Shinylive
downloadButton <- function(...) {
  tag <- shiny::downloadButton(...)
  tag$attribs$download <- NULL
  tag
}

## Fonctions ---------------------------------------------------------------
lire_gedcom <- function(f) {
  brut <- readBin(f, "raw", file.size(f))
  bom <- length(brut) >= 3 && identical(brut[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
  if (bom) brut <- brut[-(1:3)]
  if (any(brut == as.raw(0))) stop("Ce fichier n'est pas un GEDCOM en UTF-8.")
  texte <- rawToChar(brut); Encoding(texte) <- "UTF-8"
  if (!validUTF8(texte)) stop("Ce fichier n'est pas en UTF-8. Refaites l'export en UTF-8.")
  nl <- if (grepl("\r\n", texte, fixed = TRUE)) "\r\n" else "\n"
  lignes <- strsplit(texte, nl, fixed = TRUE)[[1]]
  pleines <- trimws(lignes[nzchar(trimws(lignes))])
  mauvaises <- sum(!grepl("^[0-9]{1,2} [^ ]", pleines))
  if (!length(pleines) || pleines[1] != "0 HEAD" || !"1 GEDC" %in% pleines || mauvaises > 0)
    stop("Ce fichier n'est pas un GEDCOM valide : en-tête absent ou ", mauvaises, " ligne(s) mal formée(s).")
  i <- match("1 GEDC", pleines)
  list(lignes = lignes, bom = bom, nl = nl, fin_nl = endsWith(texte, nl),
       version = if (isTRUE(grepl("^2 VERS ", pleines[i + 1]))) sub("^2 VERS ", "", pleines[i + 1]) else "non précisée",
       complet = tail(pleines, 1) == "0 TRLR")
}

lire_csv <- function(f_ref) {
  ref <- read.csv2(f_ref, colClasses = "character", encoding = "UTF-8",
                   quote = "", check.names = FALSE)
  names(ref)[1] <- sub("^\ufeff", "", names(ref)[1])
  stopifnot("Colonnes attendues absentes du CSV" =
              all(c("ark", "unitid", "iyeardeb", "iyearfin") %in% names(ref)))
  # Cote sans le numéro d'article : "3 E 63 16 5" -> "3 E 63 16"
  ref$cle <- vapply(strsplit(ref$unitid, " +"), function(p) {
    n <- if (length(p) > 1 && p[2] %in% c("E", "M")) 4 else 3
    paste(head(p, n), collapse = " ")
  }, character(1))

  ref
}

liens <- function(ls) {
  gr <- split(seq_along(ls), cumsum(!grepl("^[0-9]+ CONC( |$)", ls)))
  tx <- vapply(gr, function(i) paste0(ls[i[1]], paste(sub("^[0-9]+ CONC ?", "", ls[i[-1]]), collapse = "")), "")
  unlist(regmatches(tx, gregexpr("https?://recherche\\.archives\\.finistere\\.fr[^[:space:]]*", tx)), use.names = FALSE)
}

remplacer <- function(lignes, ref) {
  extraire <- function(x, motif) regmatches(x, regexec(motif, x))[[1]]

  chercher <- function(url) {
    res <- list(nouveau = "", cote = "", statut = "")
    nom <- basename(sub("/+$", "", sub("\\?.*$", "", url)))
    img <- extraire(url, "[?&]img=([^&]+)\\.jpg")[2]
    if (is.na(img)) { res$statut <- "image absente"; return(res) }

    if (length(m <- extraire(nom, "^([0-9])E([0-9]+)_([0-9]+)$"))) {
      cote <- paste(m[2], "E", as.integer(m[3]), as.integer(m[4]))
      cand <- ref[ref$cle == cote, ]
      an <- extraire(img, "_00[NMD]_([0-9]{4})_")[2]
      if (!is.na(an)) cand <- cand[which(cand$iyeardeb <= an & cand$iyearfin >= an), ]
    } else if (length(m <- extraire(nom, "^1R([0-9]+)$"))) {
      cote <- paste("1 R", as.integer(m[2]))
      cand <- ref[ref$cle == cote, ]
    } else if (length(m <- extraire(nom, "^6M([0-9]+)$"))) {
      cote <- paste("6 M", as.integer(m[2]))
      sous <- extraire(img, "6M_[0-9]+_([0-9]+)_")[2]
      if (!is.na(sous)) cote <- paste(cote, as.integer(sous))
      cand <- ref[ref$cle == cote, ]
    } else {
      res$cote <- nom; res$statut <- "cote non reconnue"; return(res)
    }

    res$cote <- cote
    if (nrow(cand) != 1) { res$statut <- paste(nrow(cand), "correspondances"); return(res) }
    res$nouveau <- paste0("https://recherche.archives.finistere.fr/ark:", cand$ark, "/img:", img)
    res$cote <- cand$unitid
    res$statut <- "remplacé"
    res
  }

  # Un groupe = une ligne et ses éventuelles lignes CONC
  est_conc <- grepl("^[0-9]+ CONC( |$)", lignes)
  groupes <- split(seq_along(lignes), cumsum(!est_conc))
  recoller <- function(i) paste0(lignes[i[1]], paste(sub("^[0-9]+ CONC ?", "", lignes[i[-1]]), collapse = ""))

  motif_ancien <- "https://recherche\\.archives\\.finistere\\.fr/viewer/series/medias/collections/[^[:space:]]+"
  sortie <- vector("list", length(groupes))
  journal <- list()
  personne <- ""

  for (g in seq_along(groupes)) {
    i <- groupes[[g]]
    premiere <- lignes[i[1]]
    if (startsWith(premiere, "0 ")) personne <- ""
    if (startsWith(premiere, "1 NAME ")) personne <- trimws(gsub("/", "", substring(premiere, 8)))
    ligne <- recoller(i)
    change <- FALSE
    for (url in regmatches(ligne, gregexpr(motif_ancien, ligne))[[1]]) {
      r <- chercher(url)
      journal[[length(journal) + 1]] <- data.frame(
        ligne_gedcom = i[1], personne = personne, cote = r$cote, statut = r$statut,
        ancien_lien = url, nouveau_lien = r$nouveau)
      if (r$statut == "remplacé") { ligne <- sub(url, r$nouveau, ligne, fixed = TRUE); change <- TRUE }
    }
    if (!change) { sortie[[g]] <- lignes[i]; next }

    # Redécoupage en CONC au-delà de 240 caractères, sans couper sur une espace
    niveau <- as.integer(sub(" .*", "", premiere))
    niv_conc <- if (length(i) > 1) as.integer(sub(" .*", "", lignes[i[2]])) else niveau + 1
    morceaux <- character(); prefixe <- ""
    while (nchar(ligne) > 240) {
      k <- 240
      while (substr(ligne, k, k) == " " || substr(ligne, k + 1, k + 1) == " ") k <- k - 1
      morceaux <- c(morceaux, paste0(prefixe, substr(ligne, 1, k)))
      ligne <- substring(ligne, k + 1)
      prefixe <- paste0(niv_conc, " CONC ")
    }
    sortie[[g]] <- c(morceaux, paste0(prefixe, ligne))
  }
  sortie <- unlist(sortie, use.names = FALSE)
  journal <- do.call(rbind, journal)

  list(lignes = sortie, journal = journal)
}

## Interface ---------------------------------------------------------------
ui <- page_fluid(
  theme = bs_theme(version = 5, bg = "#F5F7FA", fg = "#1B2A41", primary = "#1F4E79",
                   success = "#2E6B4F", warning = "#A8481F"),
  div(style = "max-width: 1200px ; margin: 2rem auto;",
    h2("Outil permettant de mettre à jour un fichier GEDCOM"),
    p("Remplacez les anciens liens des AD29 par de nouveaux liens ARK."),
    fileInput("ged", "Votre fichier GEDCOM :", accept = ".ged", buttonLabel = "Parcourir", placeholder = "Aucun fichier"),
    if (!file.exists(RDS_LOCAL))
      fileInput("csv", "Fichier des identifiants ARK (CSV)", accept = ".csv", buttonLabel = "Parcourir", placeholder = "Aucun fichier"),
    uiOutput("diagnostic"),
    uiOutput("resultat")
  )
)

## Serveur -----------------------------------------------------------------
server <- function(input, output, session) {
  ged <- reactive({
    req(input$ged)
    tryCatch(lire_gedcom(input$ged$datapath), error = function(e) validate(conditionMessage(e)))
  })
  ref <- reactive({
    if (file.exists(RDS_LOCAL)) return(readRDS(RDS_LOCAL))
    req(input$csv)
    tryCatch(lire_csv(input$csv$datapath), error = function(e) validate("Le CSV des identifiants est illisible ou incomplet."))
  })
  urls <- reactive(as.character(liens(ged()$lignes)))
  corrige <- reactiveVal(NULL)
  observeEvent(list(input$ged, input$csv), corrige(NULL))

  output$diagnostic <- renderUI({
    g <- ged(); u <- urls()
    ark <- u[grepl("/ark:", u, fixed = TRUE)]
    anciens <- u[grepl("/viewer/series/medias/collections/", u, fixed = TRUE)]
    autres <- setdiff(u, c(ark, anciens))
    liste <- function(titre, x) if (length(x))
      tags$details(tags$summary(sprintf("%s : %d", titre, length(x))),
                   tags$ul(style = "overflow-wrap: anywhere; font-size: .85rem;",
                           lapply(x, function(l) tags$li(tags$a(href = l, target = "_blank", l)))))
    tagList(
      div(class = "alert alert-success", style = "width: fit-content;", paste0("Fichier GEDCOM valide (version ", g$version, ").")),
      if (!g$complet) div(class = "alert alert-warning", "La ligne de fin 0 TRLR est absente : fichier peut-être incomplet."),
      h4(sprintf("%d lien(s) vers les AD29", length(u))),
      liste("Déjà au format ARK", ark),
      liste("Ancien format, à remplacer", anciens),
      liste("Autre format, non traité", autres),
      if (length(anciens)) actionButton("modifier", "Remplacer les anciens liens", class = "btn-primary my-3")
      else p("Aucun lien à remplacer.")
    )
  })

  observeEvent(input$modifier, {
    withProgress(message = "Remplacement des liens", corrige(remplacer(ged()$lignes, ref())))
  })

  output$resultat <- renderUI({
    r <- corrige(); req(r)
    ok <- r$journal$statut == "remplacé"
    tagList(
      h4(sprintf("%d lien(s) remplacé(s), %d non modifié(s)", sum(ok), sum(!ok))),
      if (any(!ok)) div(style = "overflow-x: auto;", tableOutput("restants")),
      downloadButton("dl_ged", "Télécharger le GEDCOM modifié", class = "btn-success me-2"),
      downloadButton("dl_csv", "Télécharger la correspondance (.csv)")
    )
  })

  output$restants <- renderTable({
    j <- corrige()$journal
    j[j$statut != "remplacé", c("personne", "statut", "ancien_lien")]
  })

  output$dl_ged <- downloadHandler(
    filename = function() paste0(tools::file_path_sans_ext(input$ged$name), "_liens_ark.ged"),
    content = function(file) {
      g <- ged()
      x <- paste0(paste(corrige()$lignes, collapse = g$nl), if (g$fin_nl) g$nl else "")
      con <- file(file, "wb"); on.exit(close(con))
      if (g$bom) writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
      writeBin(charToRaw(enc2utf8(x)), con)
    })

  output$dl_csv <- downloadHandler(
    filename = "correspondance_liens.csv",
    content = function(file) write.csv2(corrige()$journal, file, row.names = FALSE, fileEncoding = "UTF-8"))
}

shinyApp(ui, server)
