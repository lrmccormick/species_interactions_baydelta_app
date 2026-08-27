#Species interactions Shiny app version 2.0.1

library(shiny)
library(dplyr)
library(dbplyr)
library(tidyr)
library(DT)
library(ggplot2)
library(igraph)
library(colorspace)
library(rnaturalearth)
library(rnaturalearthdata)
library(sf)
library(viridisLite)
library(terra)
library(visNetwork)
library(webshot2)
library(htmltools)
library(htmlwidgets)
library(magick)
library(here)

# Notes from 11/3. Working on getting pdf download to look good. Trying to make 
# the plot and the legend be justified in the same way. I think it's best to pivot to
# making the legend center justified with height. Otherwise, info is updated.

########## Data set up- requirements for running code data #############
##### Read in initial DF (big one)
FW <- read.delim("Spp_int_DF_Oct25.txt", header = TRUE, sep = "\t", quote = "\"", 
                 dec = ".", fill = TRUE, comment.char = "",
                 stringsAsFactors=FALSE)
#Add in pub id to full database
pubs <- FW %>% 
  distinct(Title, Authors, Publication.Year, DOI.Link)
pubs$pub.id <- 1:nrow(pubs)
colnames(pubs) <- c("Title","Authors", "Year", "DOI", "pub.id")

FW <- FW %>% 
  left_join(pubs, by = "Title")
FW <- FW[,-c(76:78)] # removes duplicate cols

# I need a data from that separates unique combos of spp 1 and species 2. With a count of the times it was documented. Separate into just fw effects.
fw.sp <- cbind.data.frame(FW$Title, FW$Authors, FW$Publication.Year, FW$DOI.Link, FW$Loc, FW$Int.type, FW$Int, FW$Int.cat, FW$Int.info, FW$Sp1.Phylum, FW$Sp1.Order, FW$Sp1.Cat, FW$Sp1.Common, FW$Sp1.Name,
                          FW$Sp2.Phylum, FW$Sp2.Order, FW$Sp2.Cat, FW$Sp2.Common, FW$Sp2.Name, FW$pub.id)

colnames(fw.sp) <- c("Title", "Authors", "Year","DOI", "Loc", "Int.type","Int.def", "Int.cat", "Int.info", "Sp1.Phylum", "Sp1.Order", "Sp1.Cat", "Sp1.Common", "Sp1.Name",
                     "Sp2.Phylum", "Sp2.Order", "Sp2.Cat", "Sp2.Common", "Sp2.Name", "pub.id")

#Create species list (for colors/groups)
# To create the main species list for the dropdown menu
sp.list1 <-cbind.data.frame(fw.sp$Sp1.Common, fw.sp$Sp1.Phylum, fw.sp$Sp1.Order, 
                            fw.sp$Sp1.Cat, fw.sp$Sp1.Name, fw.sp$pub.id)
colnames(sp.list1) <- c("Common", "Phylum", "Order", "Cat", "Name", "pub.id")
sp.list2 <-cbind.data.frame(fw.sp$Sp2.Common, fw.sp$Sp2.Phylum, fw.sp$Sp2.Order, 
                            fw.sp$Sp2.Cat, fw.sp$Sp2.Name, fw.sp$pub.id)
colnames(sp.list2) <- c("Common", "Phylum", "Order", "Cat", "Name", "pub.id")

sp.list<- rbind.data.frame(sp.list1, sp.list2)

sp.list <- sp.list %>% 
  arrange(Common) #arrange alphabetically 
sp.list <- unique(sp.list)

###### Add the number of interactions next to the common name
species_counts <- fw.sp %>%
  dplyr::select(Sp1.Common, Sp2.Common) %>%
  pivot_longer(cols = everything(), values_to = "Common") %>%
  filter(!is.na(Common), Common != "") %>%
  count(Common, name = "n") %>%
  #arrange(desc(n)) %>%
  arrange(Common) %>% 
  mutate(label = paste0(Common, " (", n, " int.)"))

#### Grouping for species groups

catcol <- as.data.frame(unique(sp.list$Cat)) #sp.list$Cat
catcol$group <- NA
colnames(catcol) <- c("Cat", "group")
catcol$group[which(catcol$Cat== "Copepod")] <- "copepods"
catcol$group[which(catcol$Cat== "Fish")] <- "fish"
catcol$group[which(catcol$Cat== "Elasmobranch")] <- "elasmobranchs"
catcol$group[which(catcol$Cat== "Human" | catcol$Cat== "Humans")] <- "humans"
catcol$group[which(catcol$Cat== "Phytoplankton" | catcol$Cat== "Plant" | catcol$Cat== "Plants"
                   | catcol$Cat== "Algae" | catcol$Cat== "Diatom" | catcol$Cat== "Cyanobacteria"
                   | catcol$Cat== "Detritus" | catcol$Cat== "Phytobenthos")] <- "primprod"
catcol$group[which(catcol$Cat== "Crustacean" | catcol$Cat== "Amphipod")] <- "crustaceans"
catcol$group[which(catcol$Cat== "Insect" |catcol$Cat== "Insects"|catcol$Cat== "Arachnid")] <- "insects"
catcol$group[which(catcol$Cat== "Nutrients"  | catcol$Cat== "Sediment"| catcol$Cat== "Detritus")] <- "orgmat"
catcol$group[which(catcol$Cat== "Gastropod" | catcol$Cat== "Bivalve"| catcol$Cat== "Cephalopod"
                   | catcol$Cat== "Nudibranch"| catcol$Cat== "Squid")] <- "molluscs"
catcol$group[which(catcol$Cat== "Annelid" | catcol$Cat== "Polychaete" )] <- "annelids"
catcol$group[which(catcol$Cat== "Flatworm" | catcol$Cat== "Nematode" | catcol$Cat== "Trematode"
                   | catcol$Cat== "Nemertean"| catcol$Cat== "Nemertea")] <- "worms"
catcol$group[which(catcol$Cat== "Reptile" |catcol$Cat== "Amphibian")] <- "repamph"
catcol$group[which(catcol$Cat== "Microplankton" |catcol$Cat== "Nanoplankton"|catcol$Cat== "Ciliate"
                   |catcol$Cat== "Dinoflagellate"|catcol$Cat== "Dinoflagellates"|catcol$Cat== "Rotifer")] <- "microplank"
catcol$group[which(catcol$Cat== "Zooplankton" |catcol$Cat== "Mesozooplankton"
                   |catcol$Cat== "Microzooplankton")] <- "zoops"
catcol$group[which(catcol$Cat== "Anthozoan" |catcol$Cat== "Anemone"|catcol$Cat== "Hydroid"
                   |catcol$Cat== "Hydrozoan")] <- "cnidarians"
catcol$group[which(catcol$Cat== "Marine mammal" |catcol$Cat== "Mammal"|catcol$Cat== "Pinniped")] <- "mamm"
catcol$group[which(catcol$Cat== "Bird")] <- "birds"
catcol$group[which(catcol$Cat== "Sponge" |catcol$Cat== "Urochordate"|catcol$Cat== "Tunicate"
                   |catcol$Cat== "Parasite"|catcol$Cat== "Fungus"
                   |catcol$Cat== "Biofilm"|catcol$Cat== "Bacteria"| catcol$Cat== "Phoronoid"
                   |catcol$Cat== "Pathogen"|catcol$Cat== "Foram"|catcol$Cat== "Bryozoan")] <- "other"


##### Map info
#sfs- using deltamapr
# WW_Delta <- deltamapr::WW_Delta
# WW_Watershed <- deltamapr::WW_Watershed
# SFB <- deltamapr::WW_Watershed[c(418, 432:433),]
# SuisunB <- deltamapr::WW_Watershed[c(308:309, 320:325, 332:334, 411:412, 414:415),]
# check <- deltamapr::WW_Delta[c(172),]
# River <- deltamapr::WW_Watershed[c(337:338, 343,353, 367:384, 402:403, 409, 421, 425:427, 430:431, 436:437),]
# Deltaw <- deltamapr::WW_Watershed[c(161:331, 438),] 
# load sf files from deltamapr
R_Delta <- readRDS("data/R_Delta.rds")
R_Suisun <- readRDS("data/R_Suisun.rds")
SFB <- readRDS("data/SFB.rds")
SuisunB <- readRDS("data/SuisunB.rds")
Deltaw <- readRDS("data/Deltaw.rds")
River <- readRDS("data/River.rds")
check <- readRDS("data/check.rds")

#sfs- using rnaturalearth
states <- readRDS("data/states.rds")

#states <- ne_states(country = "United States of America", returnclass = "sf")
california <- states %>% filter(name == "California")
oregon <- states %>% filter(name == "Oregon")
nevada <- states %>% filter(name == "Nevada")
idaho <- states %>% filter(name == "Idaho")

#mapping/graphing dataframes
loc.list <- as.data.frame(c("All", "Coastal Pacific Ocean", "San Franscisco Bay", "Suisun Bay/Marsh", 
                            "Sacramento-San Joaquin Delta", "Tributaries"))

loc.lookup <- data.frame(short= c("All", "Pacific", "SFB", "Suisun", "Delta", "Rivers"),
                         long= c("All", "Coastal Pacific Ocean", "San Franscisco Bay", "Suisun Bay/Marsh", 
                                 "Sacramento-San Joaquin Delta", "Tributaries"),
                         stringsAsFactors = FALSE)

region_layers <- list(All= list(R_Delta, R_Suisun, SFB, SuisunB, Deltaw, River, check), Pacific= NA,
                      SFB= SFB, Suisun= list(R_Suisun, SuisunB, check),
                      Delta= list(R_Delta, Deltaw), Rivers= River)

region_colors <- c(All= "#440154FF", Pacific= NA,
                   SFB= "#3B528BFF", Suisun= "#21908CFF",
                   Delta= "#5DC863FF", Rivers= "orange")


# Define UI for application
ui <- fluidPage(

    # Application title
  titlePanel(
    title = div(
      # Row: logos on left, title block on right
      div(
        style = "display: flex; flex-direction: row; align-items: center;",
        
        # Logo column
        div(
          style = "display: flex; flex-direction: column; align-items: center; margin-right: 30px;",
          a(img(src = "casg-logo-b-on-w_500.png", height = 50, style = "margin-bottom: 10px;"),
            href = "https://caseagrant.ucsd.edu/"),
          a(img(src = "dsc-logo.png", height = 50, style = "margin-bottom: 5px;"),
            href = "https://deltacouncil.ca.gov/delta-isb/"),
          a(img(src = "BofR-horiz.png", height = 50, style = "margin-bottom: 0px;"),
            href = "http://www.usbr.gov")
        ),
        
        # Title + contact block
        div(
          style = "flex-grow: 1;",
          h2("San Francisco Bay-Delta Estuary Species Interactions", style = "font-family:Segoe UI Semibold; font-size: 34px"),
          h4("Version 2.0.2", style = "font-size: 14px; font-style: italic"),
          tags$hr(style = "border-top: 1px solid #0a7e8c; margin-top: 10px; margin-bottom: 10px; opacity: 0.7"),
          h5("Code associated with the structured literature analysis (project in development): ",
             a("https://github.com/lrmccormick/species_interactions_main", href = "https://github.com/lrmccormick/species_interactions_main")),
          h5("This work was funded by California Sea Grant, the Delta Stewardship Council, and Reclamation."),
          h5("For questions, or to use these data or figures, please contact: Lillian McCormick | lmccormick@usbr.gov")
        )
      ),
      
      # Full-width instructions section (outside the row)
      tags$hr(style = "border-top: 1px solid #0a7e8c; margin-top: 10px; margin-bottom: 10px; opacity: 0.7"),
      h4("Instructions:"),
      h5("This app displays species interactions from a structured literature review of 
         interactions from the San Francisco Bay and Sacramento-San Joaquin Delta Estuary."),
      h5("1. Select a species from the dropdown menu to view the associated interactions. The number of 
      interactions for each species is shown (# int.). In general, singular common names 
      represent a particular species and plural represents a grouping of species. (For example, 
         'Calanoid copepod' may represent", em("Paracalanus quasimodo"), "while 'Calanoid copepods' represents multiple species)."),
      h5("2. Next, select the location(s) you are interested in. The network plot and reference list will populate after a location is selected and
      will update as you select different locations. Select all locations to include all interactions."),
      h5("3. If species names overlap in the figure, drag nodes to other locations to find an arrangement where all text is visible. 
         Hover over the node of individual species to show the associated reference numbers, 
         which match the pub.id column in the reference table. ")
    ),
    windowTitle = "Bay-Delta Species Interactions"
  ),
  
  tags$hr(style = "border-top: 3px solid #0a7e8c; margin-top: 10px; margin-bottom: 20px; opacity: 0.9"),
  
    # Sidebar  
    sidebarLayout(
        sidebarPanel(
          # Drop down menu for species selection (start with one for now)
          selectInput("species", "What species are you interested in?", 
                      choices = setNames(species_counts$Common, species_counts$label),
                      selectize = TRUE,
                      selected=species_counts$Common[1]), # multiple= TRUE if can select multiple  
          # selectInput("location", "Which location(s) are you interested in?",
          #             choices = NULL,
          #             multiple = TRUE)
          selectInput("location", "Which location(s) are you interested in?",
                      choices = list("Please select a species" = ""),
                      multiple = TRUE),
          h5("Overview Map: California, USA"),
          plotOutput("staticMap", height = "200px"),
          
          h5("Map of Selected Regions"),
          plotOutput("reactiveMap", height = "300px")
      
        ),

        # Show the plot
        mainPanel(
          #width=9,
           #plotOutput("networkPlot", height = "700px"),
          
          #tags$hr(),
          fluidRow(
            column(
              visNetworkOutput("networkPlot", height = "600px"), #700
              width = 9,
              #tags$h4("Categories"),
              #uiOutput("legendNodes"),
              br(),
              downloadButton("downloadNetworkPNG", "Download PNG"),
              #downloadButton("downloadNetworkHTML", "Download HTML"),
              downloadButton("downloadNetworkPDF", "Download Network + Legend (PDF)"),
              #downloadButton("downloadPlot", "Download Network Plot"),
              p("Network plot shows interactions between different species as nodes (circles) in a given location(s). 
              Lines show connections between each species or group of species, with the color 
              indicating the first species in the interaction and the line type showing the type 
              of interaction (e.g., exploitation). Line thickness is a function of the number of publications 
              detailing that specific interaction (see reference table below). Colors represent general 
              categories of species, with turquoise showing the species of interest.")
              #Network plot code modified from Choy et al. 2017 Figure 4 (DOI: https://doi.org/10.1098/rspb.2017.2116)
              ),
            column(
              width = 3,   # narrower sidebar for the legends
              h4("Legend"),
              tags$h5("Species Categories"),
              uiOutput("legendNodes"),
              tags$hr(),
              tags$h5("Interaction Types"),
              uiOutput("legendEdges")
            )
            ), 
          
          tags$style(HTML("
            .vis-legend {
              text-align: left !important;
            }
            .vis-legend .legend-item {
              display: flex !important;
              align-items: center !important;
              gap: 8px;
              margin-bottom: 4px;
            }
            .vis-legend .legend-item .legend-shape {
              flex-shrink: 0;
            }
            .vis-legend .legend-item .legend-label {
              white-space: nowrap;
            }
            /* Edge legend: make lines visible and aligned */
            #legendEdges svg {
              width: 100%;
              height: auto;
            }
            #legendEdges line {
              stroke: gray40;
              stroke-width: 3;
              vector-effect: non-scaling-stroke;
            }
            #legendEdges .legend-line-item {
              display: flex;
              align-items: center;
              gap: 2px;
              margin-bottom: 6px;
            }
            #legendEdges span {
              font-size: 14px;
              color: #333;"))
    )),
    downloadButton("downloadRefs", "Download References (CSV)"),
    DT::dataTableOutput("refTable")
    )

server <- function(input, output) {
  
  # store current sp3
  sp3_rv <- reactiveVal()
  
  # add reactive node/edge info
  rv <- reactiveValues(nodes= NULL, edges = NULL)
  colorvalues_rv <- reactiveVal(data.frame(Common = character(), color = character()))
  
  # for ref table
  plot_pub_ids <- reactive({
    req(sp3_rv())
    unique(unlist(sp3_rv()$pub.ids))
  })
  
  filtered_refs <- reactive({
    req(plot_pub_ids())
    pubs %>% filter(pub.id %in% plot_pub_ids())
  })
  
  #Update location dropdown menu
  observeEvent(input$species, {
    req(input$species)
    
    loc_codes <- fw.sp %>%
      filter(Sp1.Common == input$species | Sp2.Common == input$species) %>%
      pull(Loc) %>%
      strsplit("[+,]") %>%
      unlist() %>%
      trimws() %>%
      unique()
    
    loc_long <- loc.lookup$long[loc.lookup$short %in% loc_codes]
    if (length(loc_long) == 0 || all(is.na(loc_long))) {
      updateSelectInput("location", choices = list("No locations found" = ""))
      return()
    }
    loc_choices <- setNames(as.list(loc_long), loc_long)
    
    updateSelectInput(
      inputId = "location",
      choices = loc_choices#,
      #selected = sort(loc_long)  # optional: preselect all
    )
  })
  
  output$staticMap <- renderPlot({
    ggplot()+
      geom_sf(data = california, fill = "gray85", color = "black") +# coastline/land base
      geom_sf(data = oregon, fill = "gray85", color = "black") +
      geom_sf(data = nevada, fill = "gray85", color = "black") +
      geom_sf(data = idaho, fill = "gray85", color = "black") +
      geom_sf(data=R_Delta, fill= "#5DC863FF" , alpha= 0.7)+
      geom_sf(data= R_Suisun, fill = "#21908CFF" , alpha= 0.7)+
      geom_sf(aes())+
      geom_sf(data= SFB, fill= "#3B528BFF", alpha= 0.7)+ #this order matters
      
      geom_sf(data= SuisunB, fill=  "#21908CFF" , alpha= 0.7)+#this order matters
      geom_sf(data= Deltaw, fill=  "#5DC863FF" , alpha= 0.7)+
      #geom_sf(data= River, fill= "#FDE725FF")+ # can't really see- fix and post
      geom_sf(data= River, fill= "orange", color= "orange")+
      geom_sf(data= check, fill=  "#21908CFF" , alpha= 0.7)+
      geom_rect(aes(xmin= -123.1, xmax=-120.7, ymin= 37.2, ymax=40.2), color= "black", alpha= 0)+
      #geom_sf(aes(fill= EcoZone))+
      coord_sf(
        xlim = c(-125, -115),
        ylim = c(32.7, 42.1),
        expand = FALSE
      )+
      theme_bw()+
      theme(
        panel.background = element_rect(fill = "#dbe9f6"),  # light ocean blue
        panel.grid = element_line(color = NA)
      )
  })
  
  #Reactive map
  output$reactiveMap <- renderPlot({
    req(input$location)
    
    #selected_layers <- region_layers[names(region_layers) %in% input$location]
    selected_short <- loc.lookup$short[loc.lookup$long %in% input$location]
    selected_layers <- region_layers[names(region_layers) %in% selected_short]
    
    valid_locs <- names(selected_layers)
    
    p <- ggplot()+
      geom_sf(data = california, fill = "gray85", color = "black")  # coastline/land base
    
 
    for (loc in valid_locs) {
      layer <- region_layers[[loc]]
      
      if (inherits(layer, "sf")) {
        # Single sf object
        p <- p + geom_sf(data = layer, fill = region_colors[[loc]], color = region_colors[[loc]], alpha = 0.8)
        
      } else if (is.list(layer)) {
        # List of sf objects
        for (sub_layer in layer) {
          if (inherits(sub_layer, "sf")) {
            p <- p + geom_sf(data = sub_layer, fill = region_colors[[loc]], color = region_colors[[loc]], alpha = 0.8)
          }
        }
      }
    }
    
    #base map layers- partially transparent
    p <- p +
      geom_sf(data=R_Delta, alpha= 0.3)+#, fill= "#35B779FF", color="#35B779FF", alpha= 0.7)+
      geom_sf(data= R_Suisun, alpha= 0.3)+ #, fill = "#31688EFF", alpha= 0.7)+
      geom_sf(data= SFB, alpha= 0.3)+#, fill= "#440154FF", alpha= 0.7)+ #this order matters
      geom_sf(data= SuisunB, alpha= 0.3)+#, fill=  "#31688EFF", alpha= 0.7)+#this order matters
      geom_sf(data= Deltaw, alpha= 0.3)+ #, fill=  "#35B779FF" , alpha= 0.7)+
      geom_sf(data= River, alpha= 0.3)+ #, fill= "orange", color= "orange")+
      geom_sf(data= check, alpha= 0.3) #, fill=  "#31688EFF" , alpha= 0.7)+# can't really see- fix and post
    
    # limits and styling
    p <- p + coord_sf(
      xlim = c(-123.1, -120.7),
      ylim = c(37.2, 40.2),
      expand = FALSE
      )+
      theme_bw()+
      theme(
        panel.background = element_rect(fill = "#dbe9f6"),  # light ocean blue
        panel.grid = element_line(color = NA)
      )

    
    p # return plot
    
  })
  
  
  # --- Render reference table ---
  output$refTable <- DT::renderDataTable({
    refs <- filtered_refs()
    req(nrow(refs) > 0)
    
    # Wrap DOI in <a> tag to make it clickable
    refs$DOI <- ifelse(
      is.na(refs$DOI) | refs$DOI == "",
      "",
      paste0("<a href='", refs$DOI, "' target='_blank'>", refs$DOI, "</a>")
    )
    
    DT::datatable(
      refs,
      escape = FALSE,  # allow HTML rendering
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  output$downloadRefs <- downloadHandler(
    filename = function() {
      paste0("references_", gsub(" ", "_", input$species), ".csv")
    },
    content = function(file) {
      refs <- filtered_refs()
      refs$DOI <- gsub("<.*?>", "", refs$DOI)  # strip <a> tags if present
      write.csv(refs, file, row.names = FALSE)
    }
  )
  
  #print(unique(fw.sp$Loc)) #test for location showing up correctly
  
  #### -- Render plot with new visNetwork format ---
  output$networkPlot <- visNetwork::renderVisNetwork({
    req(input$species)
    req(input$location, cancelOutput = TRUE)
    species <- input$species
    
    # --- Data prep (same as before) ---
    selected_codes <- loc.lookup$short[loc.lookup$long %in% input$location]
    
    if (length(selected_codes) > 0) {
      pattern <- paste0("\\b(", paste(selected_codes, collapse = "|"), ")\\b")
      sp.df <- fw.sp %>%
        filter((Sp1.Common == species | Sp2.Common == species) & grepl(pattern, Loc))
    } else {
      sp.df <- fw.sp[0, ]
    }
    
    comb <- c(unique(sp.df$Sp1.Common), unique(sp.df$Sp2.Common))
    cat <- data.frame(Cat = unique(comb)) %>%
      filter(Cat != "", !is.na(Cat))
    ID <- cbind(id = paste0("fw", seq_len(nrow(cat))), cat)
    
    sp.df <- sp.df %>%
      left_join(ID, by = c("Sp1.Common" = "Cat")) %>%
      left_join(ID, by = c("Sp2.Common" = "Cat"))
    
    sp2 <- sp.df %>%
      group_by(Title, Sp1.Common, Sp1.Cat, id.x, Sp2.Common, Sp2.Cat, id.y, Int.def) %>%
      distinct(Title, id.x, id.y, Int.def, .keep_all = TRUE)
    
    sp3 <- sp2 %>% 
      group_by(Sp1.Common, Sp1.Cat, id.x, Sp2.Common, Sp2.Cat, id.y, Int.def) %>% 
      summarise(frequency = n(),
                pub.ids = list(unique(pub.id)),
                .groups = "drop")
    
    sp3_rv(sp3)
    
    edges <- data.frame(
      from = sp3$id.x,
      to = sp3$id.y,
      weight = sp3$frequency,
      from_group = sp3$Sp1.Common,
      to_group = sp3$Sp2.Common,
      int = sp3$Int.def
    )
    
    used_ids <- unique(c(edges$from, edges$to))
    vertices <- ID[ID$id %in% used_ids, , drop = FALSE]
    
    # --- Colors and styles ---
    sp.cat <- rbind(
      data.frame(Cat = sp3$Sp1.Cat, Common = sp3$Sp1.Common),
      data.frame(Cat = sp3$Sp2.Cat, Common = sp3$Sp2.Common)
    ) %>%
      distinct(Common, .keep_all = TRUE) %>%
      left_join(catcol, by = "Cat") 
    
    groups <- unique(sp.cat$group[!is.na(sp.cat$group)])
    group_colors <- viridisLite::viridis(length(groups))
    group_color_map <- setNames(group_colors, groups)
    
    colorvalues <- sp.cat
    colorvalues$color <- group_color_map[colorvalues$group]
    colorvalues$color[colorvalues$Common == species] <- "mediumturquoise"
    
    colorvalues_rv(colorvalues)
    
    linetype_map <- c(
      "exploitation" = "solid",
      "competition" = "dashed",
      "amensalism" = "dot",
      "commensalism" = "dashdot"
    )
    
    # Convert existing colors to semi-transparent (alpha = 0.5)
    colorvalues$color_alpha <- sapply(colorvalues$color, function(col) {
      rgb_val <- grDevices::col2rgb(col, alpha = TRUE)
      grDevices::rgb(rgb_val[1], rgb_val[2], rgb_val[3],
                     alpha = 128,  # 128 out of 255 = 0.5 alpha
                     maxColorValue = 255)
    })
    
    
    
    # --- Build visNetwork nodes and edges ---
    nodes <- data.frame(
      id = vertices$id,
      label = vertices$Cat,
      group = vertices$Cat,
      #color = colorvalues$color[match(vertices$Cat, colorvalues$Common)],
      color = colorvalues$color_alpha[match(vertices$Cat, colorvalues$Common)],
      borderWidth = ifelse(vertices$Cat == species, 2, 1),
      shape = "dot",
      size = 20,
      title = sapply(vertices$Cat, function(v) {
        pubs <- sp3 %>%
          filter(Sp1.Common == v | Sp2.Common == v) %>%
          pull(pub.ids) %>%
          unlist() %>%
          unique()
        if (length(pubs) == 0) return("No references")
        paste0("<b>", v, "</b><br>References:<br>", paste(pubs, collapse = "<br>"))
      }),
      stringsAsFactors = FALSE
    ) 
    
    # Define line style patterns for each interaction type
    linetype_map <- list(
      exploitation = FALSE,                 # solid
      competition  = list(10, 10),          # dashed
      amensalism   = list(2, 8),            # dotted
      commensalism = list(15, 6, 2, 6)      # dot-dash
    )
    
    # --- Build edges data frame ---
    edges_df <- data.frame(
      from = edges$from,
      to = edges$to,
      width = 1 + edges$weight * 1.5,
      color = colorvalues$color[match(edges$from_group, colorvalues$Common)],
      smooth = TRUE,
      title = paste("Interaction:", edges$int),
      stringsAsFactors = FALSE
    )
    
    # Assign correct line type patterns
    edges_df$dashes <- lapply(edges$int, function(i) linetype_map[[i]])
    
    
    edges_df$color <- sapply(edges_df$color, function(col) {
      rgb_val <- grDevices::col2rgb(col, alpha = TRUE)
      grDevices::rgb(rgb_val[1], rgb_val[2], rgb_val[3],
                     alpha = 150,  # ~0.6 alpha
                     maxColorValue = 255)
    })
    
    legend_nodes <- data.frame(
      id    = paste0("leg_node_", seq_len(nrow(colorvalues))),
      label = colorvalues$Common,
      shape = "dot",
      size  = 14,
      color = colorvalues$color,
      font  = I(lapply(seq_len(nrow(colorvalues)), function(i) list(size = 14))),
      physics = FALSE,
      fixed = TRUE,
      stringsAsFactors = FALSE
    )
    
    legend_edges <- data.frame(
      label = c("Exploitation", "Competition", "Amensalism", "Commensalism"),
      color = "gray40",
      dashes = I(list(FALSE, list(10,10), list(2,8), list(15,6,2,6))),
      width = 2
    )
    
    # legend_nodes <- data.frame(
    #   id    = paste0("leg_node_", seq_len(nrow(colorvalues))),
    #   label = colorvalues$Common,
    #   shape = "dot",
    #   size  = 14,
    #   color = colorvalues$color,    # use opaque palette for legend
    #   font  = I(lapply(seq_len(nrow(colorvalues)), function(i) list(size = 14))),
    #   physics = FALSE,
    #   fixed = TRUE,
    #   stringsAsFactors = FALSE
    # )
    # 
    # 
    # legend_edges <- data.frame(
    #   id = paste0("leg_edge_", 1:4),
    #   label = c("Exploitation", "Competition", "Amensalism", "Commensalism"),
    #   color = c("gray40", "gray40", "gray40", "gray40"),
    #   font = I(lapply(1:4, function(i) list(size = 14, align = "middle"))),
    #   physics = FALSE,
    #   fixed= TRUE,
    #   stringsAsFactors = FALSE
    # )

    # "exploitation" = "solid",
    # "competition" = "dashed",
    # "amensalism" = "dot",
    # "commensalism" = "dashdot"
    
    #cat("Nodes:", nrow(nodes), " Edges:", nrow(edges_df), "\n") #cheat to check num of nodes/edges
    
    # --- Reactive legends based on current colorvalues and sp3 ---
    output$legendNodes <- renderUI({
      req(colorvalues)
      legend_nodes <- colorvalues %>%
        distinct(Common, color) %>%
        arrange(Common)
      
      tagList(
        lapply(seq_len(nrow(legend_nodes)), function(i) {
          tags$div(
            style = "display: flex; align-items: center; margin-bottom: 4px;",
            tags$div(
              style = paste0(
                "width: 16px; height: 16px; border-radius: 50%; ",
                "background-color:", legend_nodes$color[i], "; margin-right: 6px;"
              )
            ),
            tags$span(legend_nodes$Common[i])
          )
        })
      )
    })
    
    rv$nodes <- nodes
    rv$edges <- edges_df
    
    # --- Render interactive plot ---
    # visNetwork(nodes, edges_df, width = "100%", height = "700px") %>%
    #   visNodes(font = list(size = 14, color = "black", vadjust = -37)) %>%   # vadjust moves vertical position
    #   visEdges(smooth = TRUE) %>%
    #   visOptions(
    #     highlightNearest = TRUE,
    #     nodesIdSelection = TRUE) %>%
    #   visPhysics(stabilization = TRUE, solver= "barnesHut") %>%
    #   # visLegend(
    #   #   useGroups = FALSE,
    #   #   addNodes = legend_nodes,
    #   #   addEdges = legend_edges,
    #   #   position = "right",
    #   #   #main = "Legend",
    #   #   width = 0.25,
    #   #   #stepX = 40,
    #   #   stepY = 30
    #   # ) %>%
    #   # # visLegend(addEdges = data.frame(
    #   #   label = names(linetype_map),
    #   #   color = "black",
    #   #   dashes = c(FALSE, TRUE, TRUE, TRUE)
    #   # )) %>%
    #   visLayout(randomSeed = 123)
    
    # --- Build visNetwork with embedded legend ---
    visNetwork(nodes, edges_df, width = "100%", height = "700px") %>%
      visNodes(font = list(size = 14, color = "black", vadjust = -37)) %>%
      visEdges(smooth = TRUE) %>%
      visOptions(
        highlightNearest = TRUE,
        nodesIdSelection = TRUE
      ) %>%
      visPhysics(stabilization = TRUE, solver = "barnesHut") %>%
      # visLegend(
      #   useGroups = FALSE,
      #   addNodes = legend_nodes,
      #   addEdges = legend_edges,
      #   width = 0.25,
      #   position = "right"
      # ) %>%
      visLayout(randomSeed = 123)
    
  })
  
  # Static node legend (colors)
  output$legendNodes <- renderUI({
    legend_nodes <- colorvalues %>%
      distinct(Common, color) %>%
      arrange(Common)
    
    tagList(
      lapply(seq_len(nrow(legend_nodes)), function(i) {
        tags$div(
          style = "display: flex; align-items: center; margin-bottom: 4px;",
          tags$div(
            style = paste0(
              "width: 16px; height: 16px; border-radius: 50%; ",
              "background-color:", legend_nodes$color[i], "; margin-right: 6px;"
            )
          ),
          tags$span(legend_nodes$Common[i])
        )
      })
    )
  })

  # Static edge legend (line types)
  output$legendEdges <- renderUI({
    line_styles <- list(
      "Exploitation" = "0",       # solid
      "Competition" = "10,10",    # dashed
      "Amensalism" = "2,8",       # dotted
      "Commensalism" = "15,6,2,6" # dash-dot
    )
    
    legend_items <- lapply(names(line_styles), function(name) {
      dash <- line_styles[[name]]
      tags$div(
        style = "display: flex; align-items: left; margin-bottom: 1px; line-height: 1",
        # SVG line preview
        tags$svg(
          width = "40", height = "10",
          tags$line(
            x1 = "0", y1 = "5", x2 = "40", y2 = "5",
            style = paste0(
              "stroke:black; stroke-width:2; stroke-dasharray:", dash, ";"
            )
          )
        ),
        tags$span(name, style = "margin-left: -15px; display:inline-flex;") #changes spacing btwn line and label
        #tags$span(name, style = "margin-left: -2px; font-size: 90%;")
      )
    })
    
    do.call(tagList, legend_items)
  })
  
  # PNG download OLD DONT USE
  # output$downloadNetworkPNG <- downloadHandler(
  #   filename = function() {
  #     paste0("network_", gsub(" ", "_", input$species), ".png")
  #   },
  #   content = function(file) {
  #     req(rv$nodes, rv$edges)  # ensure they exist
  #     
  #     tmp_html <- tempfile(fileext = ".html")
  #     
  #     net <- visNetwork(rv$nodes, rv$edges, width = "100%", height = "700px") %>%
  #       visEdges(smooth = TRUE) %>%
  #       visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  #       visPhysics(stabilization = TRUE)
  #     
  #     htmlwidgets::saveWidget(net, tmp_html, selfcontained = TRUE)
  #     
  #     webshot2::webshot(
  #       url = paste0("file:///", normalizePath(tmp_html)),
  #       file = file,
  #       vwidth = 1400,
  #       vheight = 1000
  #     )
  #   }
  # )
  # output$downloadNetworkPNG <- downloadHandler(
  #   filename = function() {
  #     paste0("network_", gsub(" ", "_", input$species), ".png")
  #   },
  #   content = function(file) {
  #     tmp_html <- tempfile(fileext = ".html")
  #     
  #     # Save the current visNetwork as a standalone HTML
  #     visNetwork(nodes, edges_df, width = "100%", height = "700px") %>%
  #       visNodes(font = list(size = 14, color = "black", vadjust = -37)) %>%
  #       visEdges(smooth = TRUE) %>%
  #       visOptions(
  #         highlightNearest = TRUE,
  #         nodesIdSelection = TRUE
  #       ) %>%
  #       visPhysics(stabilization = TRUE, solver = "barnesHut") %>%
  #       visLegend(
  #         useGroups = FALSE,
  #         addNodes = legend_nodes,
  #         addEdges = legend_edges,
  #         width = 0.25,
  #         position = "right"
  #       ) %>%
  #       visLayout(randomSeed = 123) %>%
  #       htmlwidgets::saveWidget(tmp_html, selfcontained = TRUE)
  #     
  #     # Capture the HTML as PNG
  #     webshot2::webshot(tmp_html, file = file, vwidth = 1400, vheight = 1000)
  #   }
  # )
  
  # causes error with saved PNG- no legend text
  # output$downloadNetworkPNG <- downloadHandler(
  #   filename = function() {
  #     paste0("network_", gsub(" ", "_", input$species), ".png")
  #   },
  #   content = function(file) {
  #     req(rv$nodes, rv$edges, input$species)
  #     
  #     tmp_html <- tempfile(fileext = ".html")
  #     
  #     # ✅ Access and validate color data
  #     colorvalues <- isolate(colorvalues_rv())
  #     req(nrow(colorvalues) > 0)
  #     
  #     # Build legend nodes/edges using colorvalues
  #     legend_nodes <- data.frame(
  #       id    = paste0("leg_node_", seq_len(nrow(colorvalues))),
  #       label = colorvalues$Common,
  #       shape = "dot",
  #       size  = 14,
  #       color = colorvalues$color,
  #       font  = I(lapply(seq_len(nrow(colorvalues)), function(i) list(size = 14))),
  #       physics = FALSE,
  #       fixed = TRUE,
  #       stringsAsFactors = FALSE
  #     )
  #     
  #     legend_edges <- data.frame(
  #       label = c("Exploitation", "Competition", "Amensalism", "Commensalism"),
  #       color = "gray40",
  #       dashes = I(list(FALSE, list(10,10), list(2,8), list(15,6,2,6))),
  #       width = 2
  #     )
  #     
  #     # Save current visNetwork + legend
  #     net <- visNetwork(rv$nodes, rv$edges, width = "100%", height = "700px") %>%
  #       visNodes(font = list(size = 14, color = "black", vadjust = -37)) %>%
  #       visEdges(smooth = TRUE) %>%
  #       visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  #       visPhysics(stabilization = TRUE, solver = "barnesHut") %>%
  #       visLegend(
  #         useGroups = FALSE,
  #         addNodes = legend_nodes,
  #         addEdges = legend_edges,
  #         width = 0.25,
  #         position = "right"
  #       ) %>%
  #       visLayout(randomSeed = 123)
  #     
  #     htmlwidgets::saveWidget(net, tmp_html, selfcontained = TRUE)
  #     
  #     webshot2::webshot(
  #       url = paste0("file:///", normalizePath(tmp_html)),
  #       file = file,
  #       vwidth = 1400,
  #       vheight = 1000,
  #       delay = 5 #fix for legend labels not showing up
  #     )
  #   }
  # )
  
  output$downloadNetworkPNG <- downloadHandler(
    filename = function() {
      paste0("network_", gsub(" ", "_", input$species), ".png")
    },
    content = function(file) {
      req(rv$nodes, rv$edges, input$species)
      
      # ---- Access and validate color data ----
      colorvalues <- isolate(colorvalues_rv())
      req(nrow(colorvalues) > 0)
      
      # ---- Create the network plot (no visLegend — plain network only) ----
      network_plot <- visNetwork(rv$nodes, rv$edges, width = "100%", height = "700px") %>%
        visNodes(font = list(size = 14, color = "black", vadjust = -37)) %>%
        visEdges(smooth = TRUE) %>%
        visOptions(
          highlightNearest = TRUE,
          nodesIdSelection = FALSE
        ) %>%
        visPhysics(stabilization = TRUE, solver = "barnesHut") %>%
        visLayout(randomSeed = 123)
      
      # ---- Legend for species categories (manual HTML/SVG, same as PDF) ----
      legend_nodes_html <- tags$div(
        lapply(seq_len(nrow(colorvalues)), function(i) {
          tags$div(
            style = "display: flex; align-items: center; margin-bottom: 2px;",
            tags$svg(width = 14, height = 14,
                     tags$circle(cx = 7, cy = 7, r = 5,
                                 fill = colorvalues$color[i],
                                 stroke = "black",
                                 "stroke-width" = 0.4)),
            tags$span(style = "margin-left: 5px; font-size: 10pt;",
                      colorvalues$Common[i])
          )
        })
      )
      
      # ---- Legend for interaction types (manual HTML/SVG, same as PDF) ----
      line_types <- list(
        "Exploitation" = "solid",
        "Competition"  = "10,10",
        "Amensalism"   = "2,8",
        "Commensalism" = "15,6,2,6"
      )
      
      legend_edges_html <- tags$div(
        lapply(names(line_types), function(name) {
          tags$div(
            style = "display: flex; align-items: center; margin-bottom: 2px;",
            tags$svg(width = 34, height = 10,
                     tags$line(
                       x1 = 0, y1 = 5, x2 = 30, y2 = 5,
                       stroke = "black",
                       "stroke-width" = 2,
                       "stroke-dasharray" = line_types[[name]]
                     )),
            tags$span(style = "margin-left: 5px; font-size: 10pt;", name)
          )
        })
      )
      
      # ---- Combine plot + legend into layout ----
      combined_html <- tempfile(fileext = ".html")
      
      htmltools::save_html(
        htmltools::tagList(
          tags$style(HTML("
      body { font-family: sans-serif; margin: 0; }
      .container-table {
        display: flex;
        flex-direction: row;
        width: 100%;
        align-items: flex-start;
        justify-content: space-between;
      }
      .left-panel {
        flex: 3.5;
        padding: 10px;
        display: flex;
        flex-direction: column;
        justify-content: flex-start;
        align-items: center;
      }
      .network-wrapper {
        display: inline-flex;
        align-items: flex-start;
        justify-content: center;
        width: 100%;
      }
      .right-panel {
        flex: 1.5;
        padding: 10px;
        background: #fafafa;
        align-self: flex-start;
      }
      h3, h5 { margin: 4px 0; font-weight: 600; }
      select, .vis-controls, .vis-btn, .vis-export { display: none !important; }
      iframe, .html-widget { vertical-align: top !important; align-self: flex-start !important; }
    ")),
          tags$div(class = "container-table",
                   tags$div(class = "left-panel",
                            tags$div(style = "width: 900px;", class = "network-wrapper", network_plot)
                   ),
                   tags$div(class = "right-panel",
                            tags$h3("Legend"),
                            tags$h5("Species Categories"),
                            legend_nodes_html,
                            tags$hr(),
                            tags$h5("Interaction Types"),
                            legend_edges_html
                   )
          )
        ),
        file = combined_html
      )
      
      # ---- Capture as PNG ----
      webshot2::webshot(
        url = paste0("file:///", normalizePath(combined_html)),
        file = file,
        vwidth = 1200,
        vheight = 1000,
        zoom = 1.05
      )
    }
  )
  
  
  
  
  # # HTML - optional add, doesn't add much to the app
  # output$downloadNetworkHTML <- downloadHandler(
  #   filename = function() {
  #     paste0("network_", gsub(" ", "_", input$species), ".html")
  #   },
  #   content = function(file) {
  #     req(rv$nodes, rv$edges)
  # 
  #     net <- visNetwork(rv$nodes, rv$edges, width = "100%", height = "700px") %>%
  #       visEdges(smooth = TRUE) %>%
  #       visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  #       visPhysics(stabilization = TRUE)
  # 
  #     htmlwidgets::saveWidget(net, file, selfcontained = TRUE)
  #   }
  # )
  
  
  output$downloadNetworkPDF <- downloadHandler(
    filename = function() {
      paste0("network_", gsub(" ", "_", input$species), ".pdf")
    },
    content = function(file) {
      req(rv$nodes, rv$edges, input$species)
      
      # ---- Rebuild color mapping from reactive nodes ----
      colorvalues <- data.frame(
        Common = rv$nodes$label,
        color  = vapply(rv$nodes$color, function(c) {
          if (is.list(c)) c$background else c
        }, character(1))
      )
      
      # ---- Create the network plot ----
      # network_plot <- visNetwork(rv$nodes, rv$edges, width = "100%", height = "900px") %>%
      #   visEdges(smooth = TRUE) %>%
      #   visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
      #   visPhysics(stabilization = TRUE) %>%
      #   visExport(type = "png", name = "network_plot")
      network_plot <- visNetwork(rv$nodes, rv$edges, width = "100%", height = "900px") %>%
        visNodes(font = list(size = 14, color = "black", vadjust = -37)) %>%
        visEdges(smooth = TRUE) %>%
        visOptions(
          highlightNearest = TRUE,
          nodesIdSelection = FALSE   # <- TURN OFF the dropdown for the export widget
        ) %>%
        visPhysics(stabilization = TRUE, solver = "barnesHut") %>%
        visLayout(randomSeed = 123)
      
      
      # ---- Legend for species categories ----
      legend_nodes_html <- tags$div(
        lapply(seq_len(nrow(colorvalues)), function(i) {
          tags$div(
            style = "display: flex; align-items: center; margin-bottom: 4px;",
            tags$svg(width = 14, height = 14, style = "flex-shrink: 0",
                     tags$circle(cx = 7, cy = 7, r = 5,
                                 fill = colorvalues$color[i],
                                 stroke = "black",
                                 "stroke-width" = 0.4)),#,
                                 #"fill-opacity" = 0.6)),
            tags$span(style = "margin-left: 8px; font-size: 10pt;",
                      colorvalues$Common[i])
          )
        })
      )
      
      # ---- Legend for interaction types ----
      line_types <- list(
        "Exploitation" = "solid",
        "Competition"  = "10,10",
        "Amensalism"   = "2,8",
        "Commensalism" = "15,6,2,6"
      )
      
      legend_edges_html <- tags$div(
        lapply(names(line_types), function(name) {
          tags$div(
            style = "display: flex; align-items: center; margin-bottom: 4px;",
            tags$svg(width = 34, height = 10,
                     tags$line(
                       x1 = 0, y1 = 5, x2 = 30, y2 = 5,
                       stroke = "black",
                       "stroke-width" = 2,
                       "stroke-dasharray" = line_types[[name]]
                     )),
            tags$span(style = "margin-left: 5px; font-size: 10pt;", name)
          )
        })
      )
      
      # ----  Combine plot + legend into landscape layout ----
      combined_html <- tempfile(fileext = ".html")
      
      htmltools::save_html(
        htmltools::tagList(
          tags$style(HTML("
      body { font-family: sans-serif; margin: 0; }
      .container-table {
        display: flex;
        flex-direction: row;
        width: 2600px;
        align-items: flex-start;
        justify-content: flex-start;
      }
      .left-panel {
        flex: 0 0 900px;
        padding: 10px;
        display: flex;
        flex-direction: column;
        justify-content: flex-start;
        align-items: center;
      }
      .network-wrapper {
        display: inline-flex;
        align-items: flex-start;
        justify-content: center;
        width: 100%;
      }
      .right-panel {
        flex: 0 0 250px;
        padding: 10px;
        background: #fafafa;
        align-self: flex-start;
        overflow: visible;
        box-sizing: border-box;
      }
      h3, h5 { margin: 4px 0; font-weight: 600; }
      /* ensure any select/control elements are hidden in the export HTML just in case */
      select, .vis-controls, .vis-btn, .vis-export { display: none !important; }
      /* enforce top alignment for iframe/htmlwidget produced by visNetwork */
      iframe, .html-widget { vertical-align: top !important; align-self: flex-start !important; }
    ")),
          tags$div(class = "container-table",
                   tags$div(class = "left-panel",
                            tags$div(style= "width: 900px;", class = "network-wrapper", network_plot)
                   ),
                   tags$div(class = "right-panel",
                            tags$h3("Legend"),
                            tags$h5("Species Categories"),
                            legend_nodes_html,
                            tags$hr(),
                            tags$h5("Interaction Types"),
                            legend_edges_html
                   )
          )
        ),
        file = combined_html
      )
      
      message("Combined HTML saved at: ", combined_html)
     
       # ---- Capture as wide landscape PNG first ----
      tmp_png <- tempfile(fileext = ".png")
      webshot2::webshot(
        url = paste0("file:///", normalizePath(combined_html)),
        file = tmp_png,
        vwidth = 1600,
        vheight = 1400,
        zoom = 1.05
      )
      
      # ---- Wait for the PNG to actually finish writing before reading it ----
      wait_time <- 0
      while (!file.exists(tmp_png) && wait_time < 10) {
        Sys.sleep(0.5)
        wait_time <- wait_time + 0.5
      }
      
      if (!file.exists(tmp_png)) {
        stop("PNG file was not created by webshot2 within expected time (", tmp_png, ")")
      }
      
      # Extra guard: make sure file isn't a zero-byte placeholder (still being written)
      size_wait <- 0
      last_size <- -1
      repeat {
        current_size <- file.info(tmp_png)$size
        if (!is.na(current_size) && current_size > 0 && current_size == last_size) {
          break  # size stable across two checks = fully written
        }
        last_size <- current_size
        Sys.sleep(0.3)
        size_wait <- size_wait + 0.3
        if (size_wait > 10) break
      }
      
      message("PNG exists: ", file.exists(tmp_png), " | size: ", file.info(tmp_png)$size)
      
      # ---- Convert PNG to landscape PDF using magick ----
      img <- magick::image_read(tmp_png)
      magick::image_write(img, path = file, format = "pdf")
    }
  )
  
  
  #     # ----Capture as wide landscape PDF ----
  #     tmp_png <- tempfile(fileext = ".png")
  #     webshot2::webshot(
  #       url = paste0("file:///", normalizePath(combined_html)),
  #       file = tmp_png,
  #       vwidth = 1600,
  #       vheight = 1400,
  #       zoom = 1.05
  #     )
  #     # Convert PNG to landscape PDF using magick
  #     img <- magick::image_read(tmp_png)
  #     magick::image_write(img, path = file, format = "pdf")
  #   }
  # )
  
  
  
  
  
  
  
  # very old
  # # ---- PNG download ----
  # output$downloadNetworkPNG <- downloadHandler(
  #   filename = function() {
  #     paste0("network_", gsub(" ", "_", input$species), ".png")
  #   },
  #   content = function(file) {
  #     req(rv$nodes, rv$edges)
  #     # Create a temporary HTML file
  #     tmp_html <- tempfile(fileext = ".html")
  #     
  #     # Build the visNetwork and save as HTML
  #     htmlwidgets::saveWidget(
  #       visNetwork(nodes, edges_df, width = "100%", height = "700px") %>%
  #         visEdges(smooth = TRUE) %>%
  #         visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  #         visPhysics(stabilization = TRUE),
  #       tmp_html,
  #       selfcontained = TRUE
  #     )
  #     
  #     # Convert HTML snapshot to PNG
  #     webshot2::webshot(
  #       url = paste0("file:///", normalizePath(tmp_html)),
  #       file = file,
  #       vwidth = 1400,
  #       vheight = 1000,
  #       zoom = 1
  #     )
  #   }
  # )
  # 
  # # ---- HTML download ----
  # output$downloadNetworkHTML <- downloadHandler(
  #   filename = function() {
  #     paste0("network_", gsub(" ", "_", input$species), ".html")
  #   },
  #   content = function(file) {
  #     htmlwidgets::saveWidget(
  #       visNetwork(nodes, edges_df, width = "100%", height = "700px") %>%
  #         visEdges(smooth = TRUE) %>%
  #         visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
  #         visPhysics(stabilization = TRUE),
  #       file,
  #       selfcontained = TRUE
  #     )
  #   }
  # )
  
}


# Run the application 
shinyApp(ui = ui, server = server)