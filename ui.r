library(shiny)
library(leaflet)
library(shinyjs)

navbarPage(title=HTML("<div> <a href=", NetworkURL,"> <img src='ah_small_black.gif',
                      alt='Land Bird Visualizer'> </a> Land Bird Visualizer</div>"),
           position = "static-top",inverse=TRUE, collapsible = FALSE, fluid=TRUE, windowTitle = paste(Network,"Land Birds"),
           theme="https://www.nps.gov/lib/bootstrap/3.3.2/css/nps-bootstrap.min.css", id="MainNavBar",
          
  tabPanel(title="Map", style="padding: 0",
    useShinyjs(),
    
    div(class="outer",
      tags$head(includeCSS("./www/mapstyles.css") ),# brings in  css file that lets map take up whole screen
      tags$head(HTML('<link rel="icon", href="AH_small_flat_4C_12x16.png", type="image/png" />')), #icon for broswer tab
      tags$head(includeScript("https://www.nps.gov/common/commonspot/templates/js/federated-analytics.js")),
      tags$head(tags$style(HTML("
        .tab-pane {position: relative;}
        .info-icon-btn {position:absolute; top:8px; right:8px; width:28px; height:28px; border-radius:50%;
          background:#f0f0f0; color:#555; border:1px solid #ddd; display:flex; align-items:center;
          justify-content:center; font:italic bold 16px Georgia,serif; cursor:pointer; z-index:1001;}
        .info-icon-btn:hover {background:#e0e0e0; color:#222;}
        #MapInfoBtn {right:56px;}
        .info-popup-overlay {position:fixed; top:0; left:0; width:100%; height:100%;
          background:rgba(0,0,0,0.4); z-index:10699; display:none;}
        .info-popup-box {position:fixed; top:50%; left:50%; transform:translate(-50%,-50%);
          width:min(90vw,700px); max-height:80vh; overflow-y:auto; background:#fff; border-radius:8px;
          box-shadow:0 4px 20px rgba(0,0,0,0.3); z-index:10700; padding:24px; display:none;}
        .info-popup-overlay.active, .info-popup-box.active {display:block;}
        .info-popup-close {position:absolute; top:12px; right:16px; font-size:24px; color:#888;
          border:none; background:none; cursor:pointer;}
        .info-popup-close:hover {color:#333;}
          body:has([name=MapNames][value=Latin]:checked) #MapSpecies ~ .selectize-control {font-style:italic;}
          body:has([name=TableNames][value=Latin]:checked) #TableSpecies ~ .selectize-control {font-style:italic;}
          body:has([name=PlotNames][value=Latin]:checked) #PlotSpecies ~ .selectize-control {font-style:italic;}
        "))),
      tags$head(tags$script(HTML("
        $(document).on('click', '.info-icon-btn', function() {
          var id = $(this).data('target');
          $('#' + id + 'Overlay, #' + id + 'Box').addClass('active');
        });
        $(document).on('click', '.info-popup-close, .info-popup-overlay', function() {
          $('.info-popup-overlay, .info-popup-box').removeClass('active');
        });
        document.addEventListener('click', function(e) {if (!$(e.target).closest('.leaflet-popup').length) $('.leaflet-popup').remove();}, true);
      ")))
      
    ),
    
    fluidRow(
      column(2, style="padding: 0 0 0 10px",
    
     #### Map Controls Box ####
    
    div( id="MapControlPanel", class="panel panel-default well controls", 
      
      h4("Map Controls",class="panel-heading"),
      
      actionButton(inputId="MapReset", label="\u21ba Reset Data", class="btn-block", style="margin-bottom: 10px;"),
      
      tags$div(title="Choose the type of data you wish to see",
        selectizeInput(inputId="MapValues", label="Data Type:", choices=c( "Number of Species"="richness",
                "Individual Species"="individual","Bird Community Index (BCI)"="bci"))
      ),
      
      div(id="SpeciesControls",
          tags$div(title="Species to display on map",
                   selectizeInput(inputId="MapSpecies",choices=NULL,label="Species"))
      ),
      tags$div(title="Use common name, Latin name, or American Ornithological Union code",
               radioButtons(inputId="MapNames",label="Names:", choices=c("Common"="common","Latin"="Latin","AOU"="AOU"), inline=TRUE)),
      
      tags$div(title="Choose which year's data to display",
               selectizeInput(inputId="MapYear", label="Year:", selected=Years$End , choices= seq(Years$Start,Years$End,1))
      ),
      tags$div(title="Include birds at what distance from the observer?", uiOutput("MapBandSelect")),

      tags$div(title="Display maximum bird observations across all visits, or observations from a single visit", 
               uiOutput("MapVisitSelect")),
      
      tags$div(id = "ColorOptionSelector", title = "Should the color key for species richness be continuous or binned?", 
               radioButtons(inputId = "MapColorType", label = "Color Type:", choices = c("Continuous"="continuous", "Binned"="binned" ), inline = TRUE)),
      
      hr(),
      tags$div(title="Choose a park", uiOutput("ParkZoomControl")),
      hr(),
      tags$div(title="Increases size of plots for easier viewing",
               uiOutput("MapBandZoomSelect"))
    )#,
    ####  Map Layer Box ####
    # div(class="panel panel-default controls",id="ExtraLayerPanel",
    #            h4("Additional Layers", class="panel-heading"),
    #            tags$div(title="Add additional informtaion to the parks on the map.",
    #                     selectizeInput(inputId="Layers",label=NULL,choices=ExtraLayers)
    #            )
    # )
    ), #End code for column on left
  
    column(10, style="padding: 0",
         div(leafletOutput("BirdMap",width = "100%", height = "1000px"))
    )
  
  ),#end of fluidRow
  
  ##### About the Map panel ####
  tags$div(id="MapInfoBtn", class="info-icon-btn", `data-target`="MapInfo", title="About the map", "i"),
  tags$div(id="MapInfoOverlay", class="info-popup-overlay"),
  tags$div(id="MapInfoBox", class="info-popup-box",
           tags$button(class="info-popup-close", HTML("&times;")),
           h4("About the Map"), includeHTML("./www/AboutMap.html"))
),  #end of Map tab

####  Tables Tab ####
  tabPanel("Data Tables",
    column(3,
           wellPanel(class="panel panel-default controls",
                     h4("Select Data:", class="panel-heading"),
        
        actionButton(inputId="TableReset", label="\u21ba Reset Data", class="btn-block", style="margin-bottom: 10px;"),
       
        tags$div(title="Select the type of data you are interested in.",
                 selectizeInput(inputId="TableValues", label="Data Type:", 
                                choices=c("Number of Species"="richness","Individual Species"="individual", "Bird Community Index (BCI)"="bci"))
        ),
        tags$div(title="Select a park.",uiOutput("ParkTableSelect"))
      ),
      wellPanel(class="panel panel-default controls",
                h4("Options:", class="panel-heading"),
        
        tags$div(title="Select a species.",
          selectizeInput(inputId="TableSpecies",choices=NULL, label="Species")), #updated in server.r
      
        tags$div(title="Select a year.",
          selectizeInput(inputId="TableYear", label="Year:", selected=Years$End , choices= seq(Years$Start,Years$End,1))
        ),
        
        tags$div(title="Select a range of one or more years.",
                 selectizeInput(inputId="TableYear2", label="Year(s):", choices=seq(Years$Start,Years$End,1), multiple=T,
                                options=list(placeholder="All years", plugins=list("remove_button")))
        ),
        
        tags$div(title="Include birds at what distance from the observer?", uiOutput ("TableBandSelect")),
        
        tags$div(title="Show only the data for points were the bird was detected",
                 checkboxInput(inputId="TableZeroHide", label="Hide points wth no detections", value=FALSE)
        ),
        hr(),
        tags$div(title="Use common name, Latin name, or American Ornithological Union code",
          radioButtons(inputId="TableNames",label="Names:", choices=c("Common"="common","Latin"="Latin","AOU"="AOU"), inline=TRUE)),
        
        NULL
      )
    ),
    
    column(9, 
      h2(htmlOutput("ParkTableTitle")),
      DT::dataTableOutput("ParkTable"),
      br(),
      br(),
      hr(style="border: solid 1px black"),
      h2(htmlOutput("TableTitle")),
      DT::dataTableOutput("PointTable"),
      br(),
      h3("Click on any row to see that location on the map.")
    ),
    
    ##### About the tables panel ####
    tags$div(class="info-icon-btn", `data-target`="TablesInfo", title="About the tables", "i"),
    tags$div(id="TablesInfoOverlay", class="info-popup-overlay"),
    tags$div(id="TablesInfoBox", class="info-popup-box",
             tags$button(class="info-popup-close", HTML("&times;")),
             h4("About the Tables"), includeHTML("./www/AboutTables.html"))
  ),  # end Tables Tab
  
####   Graphs Tab ####
  tabPanel("Graphs",
    column(3,
           wellPanel(class="panel panel-default controls",
                     h4("Select Data:", class="panel-heading"),
                     
        actionButton(inputId="PlotReset", label="\u21ba Reset Data", class="btn-block", style="margin-bottom: 10px;"),
                     
        tags$div(title="Select a park.",uiOutput("ParkPlotSelect")),
        tags$div(title="Select a species.",
                 selectizeInput(inputId="PlotSpecies",choices=NULL,label="Species")), #updated in server.r
        
        tags$div(title="Use commmon name, Latin name, or American Ornithological Union code",
          radioButtons(inputId="PlotNames",label="Names:", choices=c("Common"="common","Latin"="Latin","AOU"="AOU"), inline=TRUE)),
        
        tags$div(title="Include birds at what distance from the observer?", uiOutput("PlotBandSelect")),
        
        tags$div(title="Display maximum bird observations across all visits, or observations from a single visit",
                 uiOutput("VisitSelect")),

        NULL
      )
    ),
    
    column(9,
      tabsetPanel(id="GraphOutputs", type="pills", 
  
        tabPanel(tags$div(title="Graphs of number of species found", "Number of Species"), value="Richness",
                 plotly::plotlyOutput("RichnessPlot"),
          textOutput("RichnessCaption")
        ),
        tabPanel(tags$div(title="Graphs of number of birds observed","Individual Species"), value="Detects",
                 plotly::plotlyOutput("DetectsPlot"),
                 htmlOutput("DetectsCaption")
        ),
        tabPanel(tags$div(title= "Graphs of Bird Community Index values","Bird Community Index"), value="BCI",
                 plotly::plotlyOutput("BCIPlot"),
          textOutput("BCICaption")
        )
      )
    ),
    tags$div(class="info-icon-btn", `data-target`="GraphsInfo", title="About the graphs", "i"),
    tags$div(id="GraphsInfoOverlay", class="info-popup-overlay"),
    tags$div(id="GraphsInfoBox", class="info-popup-box",
             tags$button(class="info-popup-close", HTML("&times;")),
             h4("About the Graphs"), includeHTML("./www/AboutGraphs.html"))
    
  ), # end graphs tab

#### Species List Tab ####
  tabPanel("Species Lists",
    column(3,
        wellPanel(class="panel panel-default controls", 
                  h4("Select Data:", class="panel-heading"),
                  
        actionButton(inputId="ListReset", label="\u21ba Reset Data", class="btn-block", style="margin-bottom: 10px;"),
                  
        tags$div(title="Choose the type of species list you want",
                   radioButtons(inputId="SpeciesListType", label=strong("Choose a species list:"),
                     choices=c("Only birds found during monitoring"="Points","All birds known from the park"="All"))),
        tags$div(title="Choose a park",uiOutput("ParkListSelect")),
        tags$div(title="Choose one or more monitoring points",uiOutput("PointListSelect")),
        NULL
      )
    ),
    column(8,
           DT::dataTableOutput("SpeciesList")
    ),
    tags$div(class="info-icon-btn", `data-target`="ListsInfo", title="About the species lists", "i"),
    tags$div(id="ListsInfoOverlay", class="info-popup-overlay"),
    tags$div(id="ListsInfoBox", class="info-popup-box",
             tags$button(class="info-popup-close", HTML("&times;")),
             h4("About the Species Lists"), includeHTML("./www/AboutLists.html"))
  ),  # end Species List tab

  navbarMenu(title="About the Project",
    tabPanel("Project Information",
             ProjectInfo
    ),
    tabPanel("Citations and References",
             Citations
    )
  )# end of About tab

           
)## end UI
