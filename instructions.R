## instructions.R
## Renders output$instructions for use in a tabPanel("Instructions", uiOutput("instructions")) in ui.R

output$instructions <- renderUI({
  
  # helper: bold label followed by a description, as a list item
  item <- function(label, text) {
    tags$li(strong(label), " ", text, style = "margin-bottom: 0.4rem;")
  }
  
  # helper: plain list item (no bold label)
  plain <- function(...) {
    tags$li(..., style = "margin-bottom: 0.4rem;")
  }
  
  # helper: sub-heading inside an accordion panel
  sub <- function(text) {
    h5(text, style = "font-weight: bold; margin-top: 1.25rem; margin-bottom: 0.5rem;")
  }
  
  tagList(
    div(
      img(src = 'Icon.png', style = "height: 12vh; margin-bottom: 1rem;"),
      h2("Instructions", style = "font-weight: bold;"),
      style = "display:flex; flex-direction:column; align-items:center; text-align:center; padding: 2rem 0 1rem 0;"
    ),
    
    div(
      style = "width: 90%; margin: 0 auto; padding: 0 1rem;",
      
      card(
        style = "padding: 1.5rem; margin-bottom: 2rem;",
        p("This page walks through each part of the RM Explorer. Select a section below to expand it. 
           A version of these instructions with screenshots is available in the ",
          a(href = "RME_User_Manual_v1.pdf",
            "User Manual",
            download = "RME_User_Manual_v1.pdf",
            target = "_blank"),
          ".",
          style = "font-size: 1rem; line-height: 1.6; margin-bottom: 0;")
      ),
      
      accordion(
        id = "instructionsAccordion",
        open = "home",
        
        # ---- Home page overview ----
        accordion_panel(
          value = "home",
          title = tagList(bs_icon("house"), " Home Page"),
          p("The home page is where you can search for compounds and certified reference materials (CRMs). It contains a sidebar 
             with two tabs: ", strong("Compound Search"), " and ", strong("CRM Search"), ".")
        ),
        
        # ---- Compound Search ----
        accordion_panel(
          value = "compoundSearch",
          title = tagList(bs_icon("search"), " Compound Search"),
          
          sub("Search Bar"),
          p("Type a compound name in the search bar. If the compound exists in the NRC repository, it will appear in the 
             dropdown list for you to select and add to the table."),
          p("If the compound does not appear in the dropdown, an option to ", strong("Add [compound name]"), 
            " will be displayed. Click this option to add the compound, and the following steps will occur automatically:"),
          tags$ul(
            item("Synonym Resolved Search:", "The compound is searched by InChIKey to account for different synonyms."),
            item("PubChem Search:", "If the compound is still not found in the repository, only its properties are retrieved 
                 from PubChem.")
          ),
          
          sub("Table Features"),
          tags$ul(
            item("Add to the Table:", "When checked, searching for a new compound adds it to the existing table. 
                 Uncheck this box to clear the table before adding a new compound."),
            item("Add All Compounds:", "Adds all compounds in the NRC repository to the compound table."),
            item("Save Table:", "Saves the current compound table as a .csv file."),
            item("Load Table:", "Allows you to upload a previously saved .csv file."),
            item("View Properties:", "Select a compound in the table and click this button to view its detailed properties.")
          ),
          
          sub("Compound Table"),
          p("The table displays information about each compound, including the CRMs in which it appears. CRMs that contain 
             all the analytes in the table are highlighted in red. This can be used to search for CRMs containing multiple 
             analytes. Click on a CRM to open a popup window containing:"),
          tags$ul(
            plain("Summary information"),
            plain("DOI"),
            plain("Date"),
            plain("Analyte table"),
            plain("Button to download the analyte table as a .csv file")
          ),
          
          sub("Table Controls"),
          tags$ul(
            item("Unselect All Rows:", "Click to unselect all highlighted rows."),
            item("Remove Selected:", "Select one or more compounds and click to remove them from the table."),
            item("Clear All:", "Removes all compounds from the table."),
            item("Filters:", "Use the search bars below each column header to filter the table.")
          )
        ),
        
        # ---- CRM Search ----
        accordion_panel(
          value = "crmSearch",
          title = tagList(bs_icon("collection"), " CRM Search"),
          p("The ", strong("CRM Search"), " tab is located below the Compound Search tab in the side panel. It contains three 
             search bars to find CRMs by:"),
          tags$ul(
            plain("Name"),
            plain("Contributor"),
            plain("Material Type")
          ),
          
          sub("Table Features"),
          tags$ul(
            item("Add Chosen CRM(s) to the Compound Table:", "Select one or more CRMs and click to add all compounds 
                 from those CRMs to the compound table."),
            item("Add All CRMs:", "Adds all CRMs from the NRC repository to the CRM table.")
          ),
          p("The CRM table has the same controls (", strong("Unselect All Rows"), ", ", strong("Remove Selected"), ", ",
            strong("Clear All"), " and column filters) as the compound table. Click a CRM name in the table to open its popup.",
            style = "margin-top: 0.75rem;")
        ),
        
        # ---- Properties ----
        accordion_panel(
          value = "properties",
          title = tagList(bs_icon("clipboard-data"), " Properties"),
          p("The main area of the home page displays detailed properties of the selected compound. Click the ", 
            strong("View Properties"), " button in the Compound Search tab to view a compound's properties."),
          
          sub("Similar Compounds"),
          p("This lists similar compounds based on the Tanimoto coefficient, if they are present in the NRC repository. 
             Select a similar compound and click ", strong("Add Compound"), " to add it to the compound table."),
          
          sub("CRM Information"),
          p("Scroll down the properties page to view the CRM Information card. This section displays:"),
          tags$ul(
            plain("The minimum and maximum mass fraction and mass concentration values for the selected compound across all NRC CRMs"),
            plain("A dropdown listing all CRMs the selected compound is featured in"),
            plain(
              "Information about the CRM selected in the dropdown, including:",
              tags$ul(
                plain("Summary information"),
                plain("DOI"),
                plain("Date"),
                plain("Analyte table"),
                plain("Button to download the analyte table as a .csv file")
              )
            )
          ),
          
          sub("Spectral Data"),
          p("Located at the bottom of the properties page. If spectral data is available for the selected compound:"),
          tags$ul(
            plain("Click ", strong("Go to Spectral Data"), " (at the top of the page) to jump directly to this section."),
            plain("Select the data type from the dropdown to display the plot."),
            item("Show metadata:", "Check this box to display metadata on the plot; uncheck to hide it."),
            item("Download the Data:", "Click this button to download the spectral data as a .csv file.")
          )
        ),
        
        # ---- Polarity-MW Plot ----
        accordion_panel(
          value = "polarityPlot",
          title = tagList(bs_icon("graph-up"), " Polarity-MW Plot"),
          p("This plot displays compounds from the compound table that have both a pKow value (polarity) and a molecular 
             weight value."),
          
          sub("Filter Options"),
          tags$ul(
            item("Filter Polarity (pKow):", "Select low polarity (\u2264 -2) or high polarity (> -2)."),
            item("Filter Molecular Weight:", "Select low molecular weight (\u2264 500) or high molecular weight (> 500)."),
            item("Show Compound Name:", "Choose \u201cYes\u201d to display compound names on the plot."),
            tags$li(
              strong("Display Options:"),
              tags$ul(
                item("All Analytes in the Compound Table:", "Displays all compounds from the compound table."),
                item("Only Selected Analytes:", "Displays only the compounds you've selected in the table.")
              ),
              style = "margin-bottom: 0.4rem;"
            ),
            tags$li(
              strong("Filter by Material Type:"), " filter compounds by",
              tags$ul(
                plain("Matrix material"),
                plain("Calibration solution"),
                plain("High-purity material")
              ),
              style = "margin-bottom: 0.4rem;"
            )
          ),
          
          sub("Colour Points by Minimum Concentration"),
          p("When a material type is selected, you can check ", strong("Color points by minimum concentration (\u00b5g/mL)"), " to:"),
          tags$ul(
            plain("Display each compound coloured according to its minimum concentration value across all NRC CRMs 
                   (points with no concentration data appear grey)."),
            plain("Hover over a point to view the full concentration range.")
          ),
          
          sub("Filtered Compounds"),
          p("Scroll down the page to see a list of compounds on the plot after filters have been applied. Click ",
            strong("Download the compound list"), " to download this list.")
        ),
        
        # ---- CMC Information ----
        accordion_panel(
          value = "cmc",
          title = tagList(bs_icon("file-earmark-text"), " CMC Information"),
          p("The CMC Information page can be found under the ", strong("More"), " tab in the navigation bar. It displays 
             information from the KCDB API. Each column uses either ", strong("Uncertainty Convention One"), " or ",
            strong("Uncertainty Convention Two"), ", as specified by the last column."),
          p(strong("Convention One"), " is used when the expanded uncertainty range spans from the smallest numerical value 
             of the uncertainty to the largest numerical value of the uncertainty found within the quantity range."),
          p(strong("Convention Two"), " is used when the expanded uncertainty range is expressed as the uncertainty of the 
             smallest value of the quantity to the uncertainty of the largest value of the quantity; i.e., there is a link 
             between the ", strong("'from'"), " entries and a link between the ", strong("'to'"), " entries for the 
             dissemination range and the expanded uncertainty range."),
          p("You may hover over the ", strong("Uncertainty Convention"), " column header in order to view this description on the page.")
        )
      ),
      
      br(), br()
    )
  )
})