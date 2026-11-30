## propertiesServer.R
## Server logic for the properties page; shows information about the compound stored in viewedCompound() (see compoundsServer.R)

#dropdown with all the crm options of the given compound
output$selectCRMdropdown = renderUI({
  req(viewedCompound())
  req(v$crms != "No results")
  pickerInput(inputId = "selectedCRM", strong("Select a CRM for the analyte of interest from the dropdown below"), 
              choices = v$crms, width = "100%")
})

#for the sketch of the molecule in the Properties tab
output$molecule <- renderPlot({
  selectedAnalyte <- req(viewedCompound())
  req(!is.na(selectedAnalyte$"Isomeric Smiles"))
  smil <- selectedAnalyte$"Isomeric Smiles"
  mol <- parse.smiles(smil)[[1]]
  req(mol)
  
  par(mar = c(0,0,0,0))
  depictor <- get.depictor(
    width = 800,
    height = 800,
    zoom = 1.0,
    style = "cow",
    annotate = "off",
    abbr = "on",
    suppressh = TRUE,
    showTitle = FALSE,
    smaLimit = 100,
    sma = NULL,
    fillToFit = TRUE
  )
  
  img <- view.image.2d(mol, depictor = depictor)
  
  plot(x = 1,
       xlab = "",
       ylab = "",
       xaxt = "n",
       yaxt = "n",
       xlim = c(0, 100),
       ylim = c(0, 100),
       main = "",
       type = "n")
  
  rasterImage(img, 1,1, 100,100)
  
}, height = function() {
  session$clientData$output_molecule_width
})

output$currentCompoundName <- renderText({
  data <- req(viewedCompound())
  paste('Showing Information on:', data$Name)
})

#the title of the crm
output$title <- renderText({
  req(viewedCompound())
  req(length(input$selectedCRM)>0)
  req(v$crms != "No results")
  if(input$selectedCRM=='No results') return('')
  if(v$data$title[1]=='No results') return('')
  HTML("<p><strong>",paste(v$data[v$data$name == input$selectedCRM, 'title'], "</strong></p>"))
})

#the summary of the crm
output$summary <- renderUI({
  req(viewedCompound())
  req(length(input$selectedCRM)>0)
  req(v$crms != "No results")
  if(input$selectedCRM=='No results') return('')
  if(v$data$title[1]=='No results') return('')
  s <- v$data$summary[v$data$name == input$selectedCRM]
  req(length(s) == 1, !is.na(s), nzchar(s))
  HTML(paste("<div style='padding:10px 0px 10px 0px;'><p><strong>Summary</strong></p><p>",
             s, "</p></div>"))
})

#text that renders when any one of the crms have spectral data, indicating it can be viewed in the Spectral Data Tab
output$hasSpectrum <- renderUI ({
  req(viewedCompound())
  req(v$crms != "No results")
  if (length(v$spectralData$SpectralLink[!is.na(v$spectralData$SpectralLink)]) > 0) {
    list(
      HTML(paste("<strong>This compound has spectral data.</strong>")),
      actionButton("showSpectrum", "Go to Spectral Data", class="btn-info")
    )
  } else {
    HTML(paste(""))
  }
 
})

#opens the spectral data tab
observeEvent(input$showSpectrum, {
  session$sendCustomMessage(
    "scrollToElement",
    list(id = "spectralDataSection")
  )
})

# min/max mass fraction and mass concentration of the selected compound across the CRMs it appears in
# (these values are calculated in compoundsServer.R and stored in getTableData$result())
output$massRange <- renderUI({
  data <- req(viewedCompound())
  req(nrow(data) == 1)
  
  #formats one of the min/max columns, matched by name so the exact unit characters do not matter
  rangeValue <- function(pattern, unit) {
    col <- grep(pattern, names(data), value = TRUE)
    if (length(col) == 0) return("No Results")
    value <- suppressWarnings(as.numeric(data[[col[1]]]))
    #0 is the placeholder used when the compound has no mass fraction/concentration in any CRM
    if (length(value) != 1 || is.na(value) || value == 0) return("No Results")
    paste(format(signif(value, 4), scientific = FALSE, big.mark = ",", trim = TRUE), unit)
  }
  
  field <- function(label, value) {
    div(
      p(strong(label),
        style = "margin-bottom: 2px; font-size: 0.8rem; color:#6c757d; text-transform:uppercase; letter-spacing:0.02em;"),
      p(value, style = "margin-bottom: 0; word-break: break-word;")
    )
  }
  
  div(
    style = "display:grid; grid-template-columns: repeat(auto-fill, minmax(200px, 1fr)); gap: 1rem 1.5rem; padding: 0.5rem 0 0.5rem 0;",
    field("Minimum Mass Fraction", rangeValue("Minimum Mass Fraction", "\u00b5g/g")),
    field("Maximum Mass Fraction", rangeValue("Maximum Mass Fraction", "\u00b5g/g")),
    field("Minimum Mass Concentration", rangeValue("Minimum Mass Concentration", "\u00b5g/mL")),
    field("Maximum Mass Concentration", rangeValue("Maximum Mass Concentration", "\u00b5g/mL"))
  )
})

# runs in the background without blocking the session
similarTask <- ExtendedTask$new(function(cid, selfKey) {
  future_promise({
    empty <- list(cid = cid, name = character(), InchiKey = character())
    
    similarCIDs <- jsonlite::fromJSON(paste0(
      "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/fastsimilarity_2d/cid/",
      cid, "/cids/JSON?MaxRecords=100"))$IdentifierList$CID
    similarCIDs <- setdiff(similarCIDs, cid)
    similarCIDs <- similarCIDs[!is.na(similarCIDs)]
    if (length(similarCIDs) == 0) return(empty)
    
    props <- jsonlite::fromJSON(paste0(
      "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/",
      paste(similarCIDs, collapse = ","), "/property/InChIKey/JSON"))$PropertyTable$Properties
    inchikeys <- props$InChIKey
    cids <- props$CID
    
    searchIds <- gsub("/", "%2F", inchikeys)
    inchilink <- paste0("https://nrc-digital-repository.canada.ca/eng/search/atom/?q=&q=",
                        searchIds, "+&q=&y1=&y2=&ps=10&s=sc&av=1")
    
    hits <- c()
    h <- curl::new_handle()
    curl::handle_setopt(h, ssl_verifypeer = 0)
    for (i in seq_along(inchilink)) {
      d <- xml2::read_html(geturl(inchilink[[i]], h)) |>
        xml2::xml_find_all(xpath = "//id") |>
        xml2::xml_text()
      if (any(grepl("urn:uuid:", d)) && inchikeys[[i]] != selfKey) hits <- c(hits, i)
    }
    if (length(hits) == 0) return(empty)
    
    synInfo <- tryCatch(
      jsonlite::fromJSON(paste0(
        "https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/",
        paste(cids[hits], collapse = ","), "/synonyms/JSON"))$InformationList$Information,
      error = function(e) NULL)
    
    firstSyn <- vapply(cids[hits], function(x) {
      idx <- if (is.null(synInfo)) NA_integer_ else match(x, synInfo$CID)
      syn <- if (is.na(idx) || is.null(synInfo$Synonym)) NULL else synInfo$Synonym[[idx]]
      if (length(syn) == 0) NA_character_ else syn[1]
    }, character(1))
    
    keep <- !is.na(firstSyn)
    list(cid = cid, name = unname(firstSyn[keep]), InchiKey = inchikeys[hits][keep])
  })
})

# start a lookup whenever a different compound is viewed
observeEvent(viewedCompound(), {
  data <- viewedCompound()
  req(data$CID)
  similarTask$invoke(data$CID, data$InchiKey)
})

output$similarCompounds <- renderUI({
  data <- req(viewedCompound())
  req(data$CID)
  
  loading <- div(class = "text-muted",
                 tags$span(class = "spinner-border spinner-border-sm", style = "margin-right:8px;"),
                 "Loading similar compounds...")
  
  status <- similarTask$status()
  if (status == "error") return(p("Couldn't load similar compounds.", style = "color:#6c757d;"))
  if (status != "success") return(loading)
  
  res <- similarTask$result()
  if (!identical(res$cid, data$CID)) return(loading)   # result belongs to a previously viewed compound
  
  req(length(getTableData$result()) > 0)
  tableKeys <- getTableData$result()$InchiKey
  
  list(
    div(pickerInput(inputId = "similarCompound",
                    label = div(strong("Similar Compounds"),
                                tooltip_ui("similarcompoundtooltip",
                                           "Shows names of compounds that are similar in our repository.
                                            Pick an option to add to the compound table.
                                            Options already in the compound table will not be selectable."),
                                style = "display:flex;"),
                    choices = res$name,
                    choicesOpt = list(disabled = as.integer(res$InchiKey %in% tableKeys)),
                    width = "100%"),
        actionButton("addSimilar", "Add Compound", class = "btn-info", style = "height:fit-content;"),
        style = "display:flex;gap:10px;align-items:center;flex-wrap:wrap;")
  )
})

#when the add compound button is clicked, adds the inchikey to the compounds table
observeEvent(input$addSimilar, {
  newList <- append(yourTableAnalytes(), input$similarCompound)
  yourTableAnalytes(newList)
})

#outputs the data pulled from pubchem (molecular formula, molecular weight, smiles, inchikey, exact mass, tpsa, pkow, pubchem link)
output$information <- renderUI({
  data <- req(viewedCompound())
  req(data$InchiKey)
  
  synonyms <- NA
  if (!is.na(data$CID)){
    synonymsLink <- paste("https://pubchem.ncbi.nlm.nih.gov/rest/pug/compound/cid/", data$CID,"/synonyms/JSON", sep="")
    synonyms <- tryCatch({
      fromJSON(synonymsLink)$InformationList$Information$Synonym[[1]]
    }, error = function(e) {
      return(NA)
    })
    synonyms <- synonyms[c(1:10)]
    synonyms <- synonyms[!is.na(synonyms)]
  }
    
  #single labeled field in the info grid, with an optional tooltip icon next to the label
  field <- function(label, value, tooltip_text = NULL, full_width = FALSE) {
    div(
      style = if (full_width) "grid-column: 1 / -1;" else NULL,
      p(
        strong(label),
        if (!is.null(tooltip_text)) tooltip(bsicons::bs_icon("info-circle", title = " "), tooltip_text),
        style = "margin-bottom: 2px; font-size: 0.8rem; color:#6c757d; text-transform:uppercase; letter-spacing:0.02em;"
      ),
      p(value, style = "margin-bottom: 0; word-break: break-word;")
    )
  }
  
  tagList(
    div(
      style = "display:grid; grid-template-columns: repeat(auto-fill, minmax(200px, 1fr)); gap: 1rem 1.5rem; padding: 0.5rem 0 1rem 0;",
      field("Synonyms", ifelse(any(is.na(synonyms)), "No Results", paste(synonyms, collapse=", ")),
            "Top 10 synonyms for this compound from PubChem", full_width = TRUE),
      field("Molecular Formula", ifelse(is.na(data$"Molecular Formula"), "No Results", data$"Molecular Formula")),
      field("Molecular Weight", ifelse(is.na(data$"Molecular Weight"), "No Results", data$"Molecular Weight")),
      field("InchiKey", ifelse(is.na(data$InchiKey), "No Results", data$InchiKey)),
      field("Exact Mass", ifelse(is.na(data$"Exact Mass"), "No Results", paste(round(as.numeric(data$"Exact Mass"), 5), "Da")),
            "Based on the most abundant isotope of each individual element."),
      field("Topological Polar Surface Area", ifelse(!is.na(data$TPSA) && data$TPSA != 0, paste(data$TPSA, "Å²"), "No Results")),
      field("pKow", ifelse(is.na(data$pKow), "No Results", data$pKow)),
      field("Smiles", ifelse(is.na(data$"Isomeric Smiles"), "No Results", data$"Isomeric Smiles"), full_width = TRUE)
    ),
    if (!is.na(data$CID)) div(
      style = "padding-top: 0.5rem;",
      strong("PubChem: "),
      a(href = paste0("https://pubchem.ncbi.nlm.nih.gov/compound/", data$CID),
        paste0("https://pubchem.ncbi.nlm.nih.gov/compound/", data$CID), target = "new")
    )
  )
})

#outputs the doi link
output$doi <- renderUI({
  req(viewedCompound())
  req(length(input$selectedCRM)>0)
  req(v$crms != "No results")
  if(input$selectedCRM=='No results') return('')
  if(v$data$title[1]=='No results') return('')
  d <- v$data$doi[v$data$name == input$selectedCRM]
  req(length(d) == 1, !is.na(d), nzchar(d))
  HTML(paste0(
    "<div style='padding:10px 0px 10px 0px;'><p><strong>Link to Certificate (DOI)</strong></p><a href=\"",
    paste0("https://doi.org/", d), "\" target=\"new\">", d, "</a></div>"))
})

#outputs the publish date for the crm
output$date <- renderUI({
  req(viewedCompound())
  req(length(input$selectedCRM)>0)
  req(v$crms != "No results")
  if(input$selectedCRM=='No results') return('')
  if(v$data$title[1]=='No results') return('')
  d <- v$data$date[v$data$name == input$selectedCRM]
  req(length(d) == 1, !is.na(d), nzchar(d))
  paste('Publication date:', d)
})

# analyte table for the selected crm
crmAnalyteTable <- reactive({
  req(viewedCompound())
  req(length(input$selectedCRM) > 0, input$selectedCRM != "No results")
  
  rmid <- v$data$id[v$data$name == input$selectedCRM]
  req(length(rmid) == 1, nzchar(rmid))
  
  con <- DBI::dbConnect(RSQLite::SQLite(), dbPath)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  DBI::dbGetQuery(con, "
    SELECT name AS Analyte, quantity AS Quantity, value AS Value,
           uncertainty AS Uncertainty, unit AS Unit, type AS Type
    FROM analyte_tables
    WHERE rmid = ?", params = list(rmid))
})

#outputs the analyte table (if it exists)
output$analyteTable <- renderDT({
  req(v$crms != "No results")
  tbl <- crmAnalyteTable()
  req(nrow(tbl) > 0)
  datatable(tbl, rownames = FALSE)
})

#download handler for the analyte table download button
output$downloadTable <- downloadHandler(
  filename = function() {
    paste("certificate data.csv")
  },
  content = function(file) {
    write.csv(crmAnalyteTable(), file, row.names = FALSE)
  }
)

#ui so that download button is only shown if the analyte table is shown
output$analyteInfoDownload <- renderUI({
  req(viewedCompound())
  req(length(input$selectedCRM)>0)
  req(v$crms != "No results")
  req(nrow(crmAnalyteTable()) > 0)
  downloadButton("downloadTable", "Download the Table as a .CSV", style = "width: fit-content;")
})

#displays this message if the analyte choosen does not have crm information (will still show the information pulled form PubChem)
output$noInfo <- renderUI({
  req(viewedCompound())
  req(v$crms == "No results")
  p("This compound does not have CRM information.")
})