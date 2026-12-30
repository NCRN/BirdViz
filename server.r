library(shiny)
library(leaflet)
library(NCRNbirds)
library(dplyr)
library(magrittr)
library(purrr)
#library(rgdal)
library(DT)
library(tidyr)
library(shinyjs)
library(htmlwidgets)
library(Hmisc)
library(jsonlite, pos=100)
library(plotly)
source('secrets.R')


BirdData<-switch(Network,
                 ERMN= importERMNbirds("./Data/ERMN"),
                 ERMN2007= importERMNbirds2007("./Data/ERMN2007"),
                 GULN= importGULNbirds("./Data/GULN"),
                 MIDN= importMIDNbirds("./Data/MIDN"),
                 NCRN= importNCRNbirds("./Data/NCRN"),
                 NETN= importNETNbirds("./Data/NETN"),
                 NCBN= importNCBNbirds("./Data/NCBN")
)

ParkList<-getParkNames(BirdData, name.class="code")
names(BirdData)<-ParkList
names(ParkList)<-getParkNames(BirdData, name.class="short")

ParkBounds<-read.csv(file="./Data/boundboxes.csv", as.is=TRUE)

birdXaxis <- function(object, years, visits) {
  years <- sort(unique(years))
  if (anyNA(visits)) visits <- seq(max(unlist(getDesign(object, info = "visits"))))
  n <- sapply(years, function(y) paste(sapply(visits, function(v) nrow(getVisits(object, years = y, visits = v))), collapse = ","))
  list(title = "Year", tickvals = years, ticktext = paste0(years, "<br>(", n, ")"))}

shinyServer(function(input,output,session){
  
## calculate the maximum number of species observed at a point in the focal park, which we'll use to set the color bands for the map points
 # for "all" visits
   maxRichnessColor <- map(BirdData, .f = function(x) {
    c(# for band 1 
    birdRichness(x, byYear = TRUE, byPoint = TRUE, band = 1) |> 
      select(Richness) |> 
      max(),
    # for band 2
    birdRichness(x, byYear = TRUE, byPoint = TRUE, band = 2) |> 
      select(Richness) |> 
      max(),
    # for band 3 
    birdRichness(x, byYear = TRUE, byPoint = TRUE, band = 3) |> 
      select(Richness) |> 
      max()
    ) |> 
      max()
  }) |> 
    suppressWarnings() |> 
    purrr::list_simplify() |> 
    max()
  
  
  #### Toggles ####
  observe({
    ### Maps
    toggle( id="SpeciesControls" , condition= (input$MapValues=="individual"))
    toggle(id="MapNames", condition=input$MapValues %in% c("richness","individual"))
    toggleState( id='SpeciesValues', condition=( input$MapSpecies!=""))
    toggle(id = "ColorOptionSelector", condition = (input$MapValues == "richness"))
    toggle(id="EBirdTitle", condition=(input$MapValues=="individual"))
    toggle(id="MapEBird", condition = (input$MapValues=="individual"))
    toggle(id="MapEBirdDays", condition =(input$MapEBird & input$MapValues=="individual")) 

    ### Tables
    toggle(id="TableSpecies", condition=input$TableValues %in% c("individual","detects"))
    toggle(id="TableNames", condition=input$TableValues%in% c("individual","detects"))
    toggle(id="TableYear", condition=input$TableValues %in% c("richness","bci") )
    toggle(id="TableYear2", condition=input$TableValues %in% c("individual") )
    toggle(id="TableZeroHide", condition=input$TableValues %in% c("individual") )
    onclick(id="AboutTables", expr= toggle(id="AboutTablesPanel"))

    ###Graphs
    toggle(id="PlotSpecies", condition=input$GraphOutputs=="Detects")
    toggle(id="PlotNames", condition=input$GraphOutputs=="Detects")
    onclick(id="AboutGraphs", expr= toggle(id="AboutGraphsPanel"))

    ### SpeciesList
    toggle(id="PointListSelect", condition=input$SpeciesListType=="Points")
    onclick(id="AboutLists", expr= toggle(id="AboutListsPanel"))
  })
  
  
  #### ReactiveValues
  
  RV<-reactiveValues(Map=F, Table=F, Plot=F)
  
  #### Map Panel ####
  
  #### Reactive Map UI Widgets ####
  ## Visits
  
  output$MapVisitSelect<-renderUI({
    radioButtons(inputId="MapVisit",label="Visit:", choices=c("All",
      as.character(seq(as.numeric(getDesign(BirdData, info= "visits")[[1]],1)))), selected="All",inline=TRUE ) 
  })
  

  ##Bands
  BandsAvailable<-getDesign(BirdData, info="bands")[[1]]
  BandChoices<-BandsAvailable$Band
  names(BandChoices)<-paste0("0-",BandsAvailable$MaxDistance, " meters")
  
  output$MapBandSelect<-renderUI({
    radioButtons(inputId = "MapBand", label="Distance from Observer:", choices=BandChoices, inline=T)
    
  })
  
  
  
  
  ## Values to use for map
  
  MapBandUse<-reactive({seq(as.numeric(input$MapBand)) })# if(input$MapBand=="All") NA else seq(as.numeric(input$MapBand)) })
  MapVisitUse<-reactive({if(input$MapVisit=="All") NA else as.numeric(input$MapVisit)})
  
  ## List of species for map - needs to be named list.
  BirdNames<-reactive({
    BN<-getChecklist(object =  BirdData, band=MapBandUse())
    TempNames<-getBirdNames(object=BirdData[[1]], names=BN, in.style="AOU", out.style=input$MapNames)
    TempNames[is.na(TempNames)]<-"Needs Name"
    names(BN)<-TempNames
    BN [order(TempNames)]
  })
  observeEvent(input$MapSpecies, RV$Map<-TRUE, ignoreInit = T)
  
  observeEvent(BirdNames(), 
               handlerExpr = {
                 updateSelectizeInput(session,inputId="MapSpecies",label="Species:", 
                                      choices=BirdNames(), options = list(placeholder='Choose a species'),
                                      selected=if(RV$Map) input$MapSpecies else BirdNames()[1])
               }
               
  )

  

  #### Zoom Control for Map ####
  output$ParkZoomControl<-renderUI({
    selectInput(inputId="ParkZoom",label="Park Zoom:", choices=c("All Parks"=Network,ParkList))
  })
  ## Zoom radius
  BandZoomChoices<-BandsAvailable$MaxDistance
  names(BandZoomChoices)<-paste0(BandsAvailable$MaxDistance, " meters")
  
  output$MapBandZoomSelect<-renderUI({
    radioButtons(inputId = "PointSize", label="Point Size:", choices=BandZoomChoices, inline=T)
    
  })
  
  TableYears<-reactive({if(is.null(input$TableYear2)) Years$Start:Years$End else input$TableYear2})
  
  #### Reset data buttons ####
  observeEvent(input$MapReset, {
    updateSelectizeInput(session, "MapValues", selected="richness")
    updateSelectizeInput(session, "MapSpecies", selected="ACFL")
    updateRadioButtons(session, "MapNames", selected="common")
    updateSelectizeInput(session, "MapYear", selected=Years$End)
    updateRadioButtons(session, "MapBand", selected=BandChoices[[1]])
    updateRadioButtons(session, "MapVisit", selected="All")
    updateRadioButtons(session, "MapColorType", selected="continuous")
    updateSelectizeInput(session, "ParkZoom", selected=Network)
    updateRadioButtons(session, "PointSize", selected=BandZoomChoices[[1]])
  })
  observeEvent(input$TableReset, {
    updateSelectizeInput(session, "TableValues", selected="richness")
    updateSelectizeInput(session, "ParkTable", selected="All")
    updateSelectizeInput(session, "TableSpecies", selected="ACFL")
    updateSelectizeInput(session, "TableYear", selected=Years$End)
    updateSelectizeInput(session, "TableYear2", selected=character(0))
    updateRadioButtons(session, "TableBand", selected=BandChoices[[1]])
    updateCheckboxInput(session, "TableZeroHide", value=FALSE)
    updateRadioButtons(session, "TableNames", selected="common")
  })
  observeEvent(input$PlotReset, {
    updateSelectizeInput(session, "ParkPlot", selected="All")
    updateSelectizeInput(session, "PlotSpecies", selected="ACFL")
    updateRadioButtons(session, "PlotNames", selected="common")
    updateRadioButtons(session, "PlotBand", selected=BandChoices[[1]])
    updateRadioButtons(session, "PlotVisit", selected="All")
  })
  observeEvent(input$ListReset, {
    updateRadioButtons(session, "SpeciesListType", selected="Points")
    updateSelectizeInput(session, "ParkList", selected=ParkList[[1]])
    updateSelectizeInput(session, "ListPointsUse", selected=character(0))
  })
  
  #### Make reset button red when setting defaults are changed ####
  observe(toggleClass(id="MapReset", class="btn-danger", condition=!identical(
    c(input$MapValues, input$MapSpecies, input$MapNames, input$MapYear, input$MapBand, input$MapVisit, input$MapColorType, input$ParkZoom, input$PointSize),
    c("richness", "ACFL", "common", Years$End, BandChoices[[1]], "All", "continuous", Network, BandZoomChoices[[1]]))))
  
  observe(toggleClass(id="TableReset", class="btn-danger", condition=!identical(
    c(input$TableValues, input$ParkTable, input$TableSpecies, input$TableYear, input$TableBand, input$TableZeroHide, input$TableNames, input$TableYear2),
    c("richness", "All", "ACFL", Years$End, BandChoices[[1]], FALSE, "common"))))
  
  observe(toggleClass(id="PlotReset", class="btn-danger", condition=!identical(
    c(input$ParkPlot, input$PlotSpecies, input$PlotNames, input$PlotBand, input$PlotVisit),
    c("All", "ACFL", "common", BandChoices[[1]], "All"))))
  
  observe(toggleClass(id="ListReset", class="btn-danger", condition=!identical(
    c(input$SpeciesListType, input$ParkList, input$ListPointsUse),
    c("Points", ParkList[[1]]))))
  
  ##### Set up Map ####
  
  output$BirdMap<-renderLeaflet({
    leaflet(BirdData) %>%
      setView(lng=mean(c(ParkBounds[ParkBounds$ParkCode==Network,]$LongE,ParkBounds[ParkBounds$ParkCode==Network,]$LongW)),
              lat=mean(c(ParkBounds[ParkBounds$ParkCode==Network,]$LatN,ParkBounds[ParkBounds$ParkCode==Network,]$LatS)),
              zoom=8 ) %>%
      setMaxBounds(lng1=ParkBounds[ParkBounds$ParkCode==Network,]$LongE,lng2=ParkBounds[ParkBounds$ParkCode==Network,]$LongW,
                   lat1=ParkBounds[ParkBounds$ParkCode==Network,]$LatN, lat2=ParkBounds[ParkBounds$ParkCode==Network,]$LatS)
  })
  

  
  #### Make map with Base Layer and Layer Controls ####
  
  NPSAttrib<-HTML("&copy; <a href='http://mapbox.com/about/maps' target='_blank'>Mapbox</a> 
                  &copy; <a href='http://openstreetmap.org/copyright' target='_blank'>OpenStreetMap</a> contributors | 
                  <a class='improve-park-tiles' href='http://www.nps.gov/npmap/park-tiles/improve/' 
                  target='_blank'>Improve Park Tiles</a>")
  # load mapbox key from 'secrets' file
  source("./secrets.R")
  NPSbasic<-paste0("https://atlas-stg.geoplatform.gov/styles/v1/atlas-user/ck58pyquo009v01p99xebegr9/tiles/256/{z}/{x}/{y}@2x?access_token=", mapboxKey)
  
  NPSimagery=paste0("https://atlas-stg.geoplatform.gov/styles/v1/atlas-user/ck72fwp2642dv07o7tbqinvz4/tiles/256/{z}/{x}/{y}@2x?access_token=", mapboxKey)
  
  NPSslate=paste0("https://atlas-stg.geoplatform.gov/styles/v1/atlas-user/ck5cpvc2e0avf01p9zaw4co8o/tiles/256/{z}/{x}/{y}@2x?access_token=", mapboxKey)
  
  NPSlight=paste0("https://atlas-stg.geoplatform.gov/styles/v1/atlas-user/ck5cpia2u0auf01p9vbugvcpv/tiles/256/{z}/{x}/{y}@2x?access_token=", mapboxKey)
  
  
  
  ## Add tiles
  observe({
    leafletProxy("BirdMap") %>%
      
      clearTiles() %>%
      
      addTiles(group="Map", urlTemplate=NPSbasic, attribution=NPSAttrib, options=tileOptions(minZoom=8)) %>%
      addTiles(group="Imagery",urlTemplate=NPSimagery, attribution=NPSAttrib, options=tileOptions(minZoom=8)) %>%
      addTiles(group="Slate", urlTemplate=NPSslate, attribution=NPSAttrib, options=tileOptions(minZoom=8) ) %>%
      addTiles(group="Light", urlTemplate=NPSlight, attribution=NPSAttrib, options=tileOptions(minZoom=8) ) %>%
      addLayersControl(map=., baseGroups=c("Map","Imagery","Light","Slate"), options=layersControlOptions(collapsed=T))
  })
  
  ## add circles
  observe({
    req(circleData()$Values)
    
    input$Layers
    
    leafletProxy("BirdMap") %>%
      clearGroup("Circles") %>%
      addCircles(data=circleData(), lng=circleData()$Longitude, lat=circleData()$Latitude, layerId=circleData()$Point_Name, group="Circles", color=MapColors()(circleData()$Values),
                 fillColor = MapColors()(circleData()$Values), opacity=0.8, radius=as.numeric(input$PointSize), fillOpacity = 1)
  })
  

  #### Zoom the map ####
  observe({
    req(input$ParkZoom)
    isolate({
      BoundsUse<-reactive({ as.numeric(ParkBounds[ParkBounds$ParkCode==input$ParkZoom,2:5]) })
      leafletProxy("BirdMap") %>% fitBounds(lat1=BoundsUse()[1],lng1=BoundsUse()[2],lat2=BoundsUse()[3],lng2=BoundsUse()[4])
    })
  })
  
  
  #### Circle Data ####
  
  ### based on input$mapvalues, get relevant data and add it to map
  
  circleData<-reactive({
    req(input$MapValues, input$MapVisit)
    req(MapBandUse() | is.na(MapBandUse()) ) # needed as NA indicates "any distance" here.
    P<-getPoints(BirdData,years=input$MapYear)
    switch(input$MapValues,
           
           richness= return(P %>% left_join(birdRichness(BirdData, years=input$MapYear, band=MapBandUse(),
                                                    visits=MapVisitUse(), byPoint=T) %>% rename(Values=Richness))

           ),
           
           individual={
             X<-CountXVisit(object=BirdData,years=input$MapYear,AOU=input$MapSpecies, band=MapBandUse(), visits=MapVisitUse(), 
                                                                                              max=(input$MapVisit=="All") )
             if(input$MapVisit=="All") return(P %>% left_join(X %>% dplyr::select(Point_Name,Max) %>% rename(Values=Max))) else{
               return(P %>% left_join(X %>% dplyr::select(Point_Name,starts_with("Visit")) %>% rename(Values=2) ))
             }
           },
           bci={withProgress(message="Calculating...  Please Wait",value=1,
              return(P %>% left_join(BCI(object=BirdData, years=input$MapYear,points=P$Point_Name, band=MapBandUse(), 
                              visits=MapVisitUse(),type= {if(Network == "NETN") "NETN_Forest_BCI" else "Cent_Appal"}) %>% 
                arrange(BCI_Category) %>% 
                rename(Values=BCI_Category) %>% 
                mutate(Values=factor(Values, levels=c("Low Integrity","Medium Integrity","High Integrity","Highest Integrity"))) %>% 
                dplyr::select(Point_Name,BCI,Values) )  )
           )}
    )
  })
  
  #### Circle Legends ####
  circleLegend<-reactive({
    switch(input$MapValues,
           richness="# of Species",
           individual={req(input$MapSpecies)
             Name<-getBirdNames(object=BirdData[[1]], names=input$MapSpecies, in.style="AOU", out.style=input$MapNames)
             if(input$MapNames=="Latin") Name<-paste0("<em>",Name,"</em>")
             paste0(Name, "s<br>Detected")},
           bci="Bird Community Index")})
  
  #### Color function for circles ####
  MapColors<-reactive({
    req(circleData()$Values)
    switch(input$MapValues,
           richness = switch(input$MapColorType,
                             continuous = colorNumeric(palette="viridis",
                                                       domain = #(0,maxRichnessColor +2),#
                                                         circleData()$Values,
                                                       reverse = TRUE),
                             binned = colorBin(palette = c("red", "yellow","green", "blue"),
                                               bins = c(0,1,10, 20, 30),
                                               pretty = FALSE,
                                               domain = c(0,maxRichnessColor +2))),
           individual=colorFactor(palette="viridis", domain=0:8,reverse = TRUE),
           bci=colorFactor(palette="BuGn",ordered = TRUE,
                           domain=c("Low Integrity","Medium Integrity","High Integrity","Highest Integrity"))
    )
  })  
  
  
  #### Figure out values for Map legend ####
  LegendValues<-reactive({
    unique(circleData()$Values)
  })
  
  #### Add Legend ####
  
  observe({
    #due to poor placement of "Not Visited" in legend, NA values are filtered here - revisit when that RLeaflet bug is fixed.
    leafletProxy("BirdMap") %>%
      removeControl(layerId="CircleLegend") %>%
      addLegend(map=., layerId="CircleLegend",pal=MapColors(),
                values=LegendValues()[(!is.na(LegendValues()))],opacity=1,na.label="Not Visited", 
                title=circleLegend(), className="panel panel-default info legend" )
  })
  
  #### Popup for user hovering on a circle ####
  observeEvent(input$BirdMap_shape_mouseover, {

    ShapeOver<-input$BirdMap_shape_mouseover


    leafletProxy("BirdMap") %>% {
     # clearPopups() %>% {
        switch(ShapeOver$group,
               Circles= addPopups(map=.,lat=ShapeOver$lat+.001, lng=ShapeOver$lng, layerId="MouseOverPopup",
                                  options=popupOptions(className="hover-popup", closeButton=FALSE),
                  popup=switch(input$MapValues,
                    richness=paste0(ShapeOver$id, ': ',circleData()[circleData()$Point_Name==ShapeOver$id,]$Values, " Species"),

                    individual=paste(collapse="<br/>", paste(ShapeOver$id,"<br/>"),
                      paste(circleData()[circleData()$Point_Name==ShapeOver$id,]$Values,"detected", collapse=" ")),

                    bci=paste(sep="<br/>", ShapeOver$id, paste0('BCI Value: ',circleData()[circleData()$Point_Name==ShapeOver$id,]$BCI),
                      paste('BCI Category: ', circleData()[circleData()$Point_Name==ShapeOver$id,]$Values) )
                    )
               )
        )}
  })
  
  #### remove mouse over popups when the mouse leaves ####
  observeEvent(input$BirdMap_shape_mouseout,{
    Sys.sleep(0.1)
    leafletProxy("BirdMap") %>% removePopup(layerId="MouseOverPopup")
  })

  
  #### Popup for user clicking on a shape ####
  observeEvent(input$BirdMap_shape_click, {  
  
    ShapeClick<-input$BirdMap_shape_click

    leafletProxy("BirdMap") %>% 
      clearPopups() %>% {
        switch(ShapeClick$group,
          Circles= addPopups(map=.,lat=ShapeClick$lat, lng=ShapeClick$lng, 
            popup=switch(input$MapValues,
            
              richness=  paste(collapse="<br/>",
                paste(ShapeClick$id, ':',circleData()[circleData()$Point_Name==ShapeClick$id,]$Values, "Species","<br/>","<br/>",collapse=" "),
                paste({Name<-getChecklist(BirdData,points=ShapeClick$id, years=input$MapYear,band=MapBandUse(),visit=MapVisitUse(),
                                          out.style=input$MapNames)
                if(input$MapNames=="Latin") paste0("<i>",Name,"</i>") else Name},collapse="<br/>") ),
                                                 
                individual=paste(collapse="<br/>", 
                                 paste(ShapeClick$id,"<br/>"),
                                 paste(circleData()[circleData()$Point_Name==ShapeClick$id,]$Values,
                                       {Name<-getBirdNames(object=BirdData[[1]], names=input$MapSpecies, in.style="AOU", out.style=input$MapNames)
                                       if(input$MapNames=="Latin") paste0("<i>",Name,"</i>") else Name},
                                       "detected", collapse=" ")),,
                                               
                  bci=paste(sep="<br/>", ShapeClick$id,paste0('BCI Value: ',circleData()[circleData()$Point_Name==ShapeClick$id,]$BCI),
                     paste('BCI Category: ', circleData()[circleData()$Point_Name==ShapeClick$id,]$Values) )
              )
            )#,
            #Ecoregions=, Forested=,addPopups(map=.,lat=ShapeClick$lat, lng=ShapeClick$lng, popup=ShapeClick$id)
    )}
  })
  
  
  #### Add additional layers ####
  # withProgress(message="Loading ...  Please Wait",value=1,{
  #   Ecoregion<-readOGR(dsn="./Maps/Ecoregion.geojson",encoding="OGRGeoJSON")
  #   Forested<-readOGR(dsn="./Maps/Forests.geojson",encoding="OGRGeoJSON")
  # })
  # 
  # observe({
  #   leafletProxy("BirdMap") %>% {
  #     switch(input$Layers,
  #            None=clearGroup(.,group=c("Ecoregions","Forested")) %>% removeControl(.,"LayerLegend"),
  #            
  #            Ecoregions=clearGroup(.,group="Forested") %>%
  #              addPolygons(.,data=Ecoregion, group="Ecoregions",layerId=Ecoregion$MapClass, stroke=FALSE,
  #                          fillOpacity=.65, color=colorFactor("RdYlBu", levels=Ecoregion$MapClass)(Ecoregion$MapClass)),
  #            
  #            Forested=clearGroup(.,group="Ecoregions") %>%
  #              addPolygons(.,data=Forested, group="Forested", layerId=Forested$MapClass, stroke=FALSE,
  #                          fillOpacity=.65, color=colorFactor("Greens",levels=Forested$MapClass)(Forested$MapClass))
  #     )}
  # })
  
  #### Add layer legends ####
  # observe({
  #   leafletProxy("BirdMap") %>%   
  #     removeControl(layerId="LayerLegend") %>%
  #     {switch(input$Layers,
  #             None=NA,
  #             Ecoregions= addLegend(.,title="Layer Legend",pal=colorFactor("RdYlBu", levels=Ecoregion$MapClass),
  #                                   values=Ecoregion$MapClass, layerId="LayerLegend"),
  #             Forested= addLegend(.,title="Layer Legend",pal=colorFactor("Greens",levels=Forested$MapClass), values=Forested$MapClass,
  #                                 layerId="LayerLegend")
  #     )}
  # })

  #########################################  Data Table Functions  ########################################################
  
  
  #### Render Controls for Tables and figure out user inputs ####
  
  #### Make Park Control and decide which park is requested ####
  output$ParkTableSelect<-renderUI({
    selectizeInput(inputId="ParkTable",label="Park:", choices=c("All Parks"="All", ParkList ), selected="All" ) 
  })
  
  
  TableParkUse<-reactive({ req(input$ParkTable)
    if (input$ParkTable=="All") BirdData else BirdData[input$ParkTable] })  
  
  
  output$TableBandSelect<-renderUI({
    radioButtons(inputId = "TableBand", label="Distance from Observer:", choices=BandChoices, inline=T)
    
  })
  TableBandUse<-reactive({seq(as.numeric(input$TableBand)) })
  
  #### Make bird species control and figure out name for Captions and Titles ####
  BirdTableNames<-reactive({
    req(input$ParkTable)
    BN2<-getChecklist(object = TableParkUse() ) 
    TempNames2<-getBirdNames(object=BirdData[[1]], names = BN2, in.style = "AOU", out.style = input$TableNames)
    TempNames2[is.na(TempNames2)]<-"Needs Name"
    names(BN2)<-TempNames2
    BN2 [order(TempNames2)]
  })

  observeEvent(input$TableSpecies, RV$Table<-TRUE, ignoreInit = T)
  
  observeEvent(BirdTableNames(), 
    handlerExpr = {
      updateSelectizeInput(session,inputId="TableSpecies",label="Species:", 
          choices=BirdTableNames(), options = list(placeholder='Choose a species'),
          selected=if(RV$Table) input$TableSpecies else BirdTableNames()[1])
      }
  
    )
  
  
  #### Bird name to use for titles and captions ####
  BirdName<-reactive({
    req(input$TableSpecies)
    Name<-getBirdNames(object=BirdData[[1]], names=input$TableSpecies, in.style="AOU", out.style=input$TableNames)
    if(input$TableNames=="Latin") paste0("<i>",Name,"</i>") else Name})
  
  
  #### Band to display in titles and captions ####
  
  BandOut<-reactive({
    req(input$TableBand)
    paste0("0-",BandsAvailable %>% filter(Band==input$TableBand) %>% pull(MaxDistance), " meters")
  })
  
  
  #### Data, Captions, Titles, for the Tables ####
  
  #### Individual tables, titles, captions, base data used to calculate other tables ####
  
  IndividualBase<-reactive({
    req(input$TableYear, input$TableBand, input$TableSpecies)
    CountXVisit(object=BirdData, years=TableYears(), band=TableBandUse(), AOU=input$TableSpecies, max = TRUE)
  })
  
  IndividualPoint<-reactive({
    IndividualBase() %>% 
      {if(input$TableZeroHide)  filter_at(.,vars(starts_with("Visit")), any_vars(.!=0)) else . } %>% 
      {if (input$ParkTable!="All") filter(.,Admin_Unit_Code==input$ParkTable) else .} %>% 
      rename_at(vars(starts_with("Visit")),  ~sub("Visit", "Visit ", .x)) %>% 
      mutate(Park=factor(getParkNames(object=BirdData[Admin_Unit_Code]) ), "Point Name"=factor(Point_Name) ) %>% 
      dplyr::select(Park, `Point Name`, Year, starts_with("Visit"), Maximum=Max)
  })
  
  IndividualPark<-reactive({
    IndividualBase() %>% 
      group_by(Admin_Unit_Code) %>% 
      dplyr::summarize_at(vars(starts_with("Visit"), Max), mean, na.rm=T) %>% 
      dplyr::select_at(vars(starts_with("Visit"), Max)) %>%
      rbind(c(IndividualBase() %>% 
                summarize_at(vars(starts_with("Visit"), Max), mean, na.rm=T) %>%
                dplyr::select_at(vars(starts_with("Visit"), Max)))) %>% 
      round(digits=2) %>% 
      rename_at(vars(starts_with("Visit")),  ~sub("Visit", "Mean Visit ", .x)) %>%
      rename(Maximum=Max) %>% 
      t() %>%
      "colnames<-"(c(getParkNames(BirdData)[getParkNames(BirdData,"code") %in% unique(IndividualBase()$Admin_Unit_Code)], "All Parks"))
  })
  
  
  IndividualPointTitle<-reactive({paste(BirdName()," Data")})
  
  IndividualPointCaption<-reactive({  paste0('Number of ',BirdName(),'s detected at each monitoring point from ', min(TableYears()),' to ', max(TableYears()),'. This table includes birds detected at ',BandOut(),' from the observer. To see all instances where the bird was detected, and not instances where the bird was absent, choose the "Individual Species - All detections" table instead.')
  })
  
  IndividualParkTitle<-reactive({paste("Mean number of ",BirdName()," Detected per Point")})
  
  IndividualParkCaption<-reactive({
    req(BirdName(), input$TableYear, BandOut())
    paste0("Mean number of ",BirdName(),"s detected per monitoring point in each park from ",min(TableYears())," to ", max(TableYears()),". 
    This is the number of birds detected during a visit divided by the number of monitoring points visited. This table includes birds found at ",
    BandOut()," from the observer.") 
  })
  
  
  ####  Richness tables, titles, captions ####
  
  RichnessPoint<-reactive({
    req(TableParkUse(), input$TableYear, TableBandUse() )
    getPoints(TableParkUse(),years=input$TableYear) %>% 
    left_join(birdRichness(TableParkUse(),years=input$TableYear, band=TableBandUse(),byPoint=T))  %>% 
    mutate(Park=factor(getParkNames(object=BirdData[Admin_Unit_Code]))) %>% 
    dplyr::select(Park,`Point Name`=Point_Name, Species=Richness )
  })
  
  RichnessPark<-reactive({
    data.frame(c(birdRichness(BirdData, years=input$TableYear, band=TableBandUse(),output="list"), 
                 birdRichness(BirdData, years=input$TableYear, band=TableBandUse() ))) %>%
      rbind (c(sapply(getPoints(BirdData,years=input$TableYear,output="list"),nrow),
               nrow(getPoints(BirdData,years=input$TableYear)))) %>% 
      "colnames<-"(c(getParkNames(BirdData),"All Parks")) %>% 
      "row.names<-"(c("Species","Monitoring Points")) %>% 
      select_if(colSums(.)>0) 
  })
  
  RichnessPointTitle<-reactive({
    paste0("Number of Species Detected per Monitoring Point: ",input$TableYear)})
  
  RichnessPointCaption<-reactive({  paste0("The number of different species found at each monitoring point during ", 
    input$TableYear," based on detections at ", BandOut()," from the observer. Note that monitoring began later at some points 
    than at others.")
  })
  
  RichnessParkTitle<-reactive({paste0("Number of Species Detected per Park: ",input$TableYear)})
  
  RichnessParkCaption<-reactive({paste0("Number of species detected in the parks in ",input$TableYear," based on detections at ", BandOut()," from the observer. Parks differ in the number of monitoring points and points differ in the number of years they have been visited, so differences between parks and years may be partially due to differences in sampling.") })
  
  
  ####  BCI tables, titles, captions, basedata used to calculate other tables  ####
  
  BCIBase<-reactive({
    withProgress(message="Calculating...  Please Wait",value=1,{
     temp <-  BCI(object=BirdData, years=input$TableYear , band=TableBandUse(), type={if(Network == "NETN") "NETN_Forest_BCI" else "Cent_Appal"} )
       # if BCIBase is NULL (i.e. there is no data in that year), then an error is printed... make an empty tibble instead to fill the BCIBase object
     if(is.null(temp)) {
       temp <- tibble()     
     } else {
         temp
       }
      })
  })    
  
  
  BCIPoint<-reactive({
    if(nrow(BCIBase()) > 0) {
      BCIBase() %>% 
        {if (input$ParkTable!="All") filter(.,Admin_Unit_Code==input$ParkTable) else .} %>%
        dplyr::select(Admin_Unit_Code, Point_Name,BCI,BCI_Category) %>% 
        mutate(Park=factor(getParkNames(object=BirdData[Admin_Unit_Code]))) %>% 
        select(Park, "Point Name"=Point_Name, "BCI Category"=BCI_Category)
    } else {
      # Following line of code is adapted from this Source - https://stackoverflow.com/a/72348714
      # Posted by R Moore, modified by community. See post 'Timeline' for change history
      # Retrieved 2026-12-29, License - CC BY-SA 4.0
      tibble::tibble(!!!c("Park","Point Name","BCI Category"), .rows = 0, .name_repair = ~ c("Park","Point Name","BCI Category"))
}
  })
  
  
  BCIPark<-reactive({
    if(nrow(BCIBase()) > 0) {
    BCIBase() %>% 
      group_by(Admin_Unit_Code) %>% 
      dplyr::summarize("Mean BCI" = round (mean(BCI), digits=1)) %>%    
      dplyr::select(`Mean BCI`) %>%
      rbind(round(mean(BCIBase()$BCI),digits=1 )) %>% 
      mutate("Park BCI Category"=
               c("Low Integrity", "Medium Integrity","High Integrity","Highest Integrity")[findInterval(`Mean BCI`,
                                                                                                        vec=c(0,40.1,52.1,60.1,77.1))] ) %>% 
      t() %>% 
      "colnames<-"(c(getParkNames(BirdData)[getParkNames(BirdData,"code") %in% unique(BCIBase()$Admin_Unit_Code)],"All Parks")  )
    } else {
      # Following line of code is adapted from this Source - https://stackoverflow.com/a/72348714
      # Posted by R Moore, modified by community. See post 'Timeline' for change history
      # Retrieved 2026-12-29, License - CC BY-SA 4.0
      tibble::tibble(!!!c("All Parks"), .rows = 0, .name_repair = ~ c("All Parks"))
      
    }
      })  #complicated colnames statement covers the case where some park have no data in certain years. 

  

  BCIPointTitle<-reactive(paste0("Bird Community Index by Point: ",input$TableYear))
  
  BCIPointCaption<-reactive({paste0("The Bird Comminity Index (BCI) for each monitoring point during ", input$TableYear," based on detections at ", BandOut(),
    " from the observer. Note that monitoring began later at some points than at others. The BCI  is an index of ecological integrity 
    (O'Connell et al., 1998, 2000). Each point is assigned a BCI score based on the species of birds found. Scores are then assigned to one of four 
    BCI categories: Low, Medium, High or Highest Integrity. These scores are averaged to give a park-wide score. Note that the BCI of individual points 
    may fluctuate from year to year due to random sampling as well as due to changes in the environment.") })
  
  BCIParkTitle<-reactive({paste0("Bird Community Index by Park: ",input$TableYear) })
  
  BCIParkCaption<-reactive({  paste0("The Bird Comminity Index (BCI) for each park during ", input$TableYear," based on detections at ", BandOut(),
    " from the observer. The BCI  is an index of ecological integrity (O'Connell et al., 1998, 2000). Each park is assigned a BCI score by averaging point 
    scores, which in turn are based on the species of birds found. Scores are then assigned to one of four BCI categories: Low, Medium, High or Highest 
    Integrity.")})
  
  #### Create Tables and Title outputs ####
  
  ### Point Table title:
  
  output$TableTitle<-renderText({

    switch(input$TableValues,
           individual=IndividualPointTitle(),
           richness=RichnessPointTitle(),
           bci=BCIPointTitle()
    )
  })
  
  ###Point Table Caption  
  PointTableCaption<-reactive({
    req(input$TableYear)

    switch(input$TableValues,
           individual=IndividualPointCaption(),
           richness= RichnessPointCaption(),
           bci=BCIPointCaption() 
    )
  })
  
  ### Park Table title:
  
  output$ParkTableTitle<-renderText({

    switch(input$TableValues,
           individual=IndividualParkTitle(),
           richness=RichnessParkTitle(),
           bci=BCIParkTitle()
    )
  })
  
  ###Park Table Caption  
  ParkTableCaption<-reactive({

    switch(input$TableValues,
           individual=IndividualParkCaption(),
           richness=RichnessParkCaption(),
           bci=BCIParkCaption()
    )
  })
  
  
  PointTableData<-reactive({
  req(RichnessPoint())
    switch(input$TableValues,
           individual=IndividualPoint(),
           richness=RichnessPoint(),
           bci=BCIPoint())
  })
  
  ParkTableData<-reactive({

    switch(input$TableValues,
           individual=IndividualPark(),
           richness=RichnessPark(),
           bci=BCIPark())
  })
  
  output$PointTable<-
      DT::renderDataTable( 
      if(nrow(BCIBase()) > 0) {
        datatable(
          data=PointTableData(),rownames=F,caption=HTML(PointTableCaption()), 
          class="display compact",selection="single", #extensions="TableTools", 
          options=list(dom = 'T<"clear">lfrtip',
                       lengthMenu=c(10, 25, 100, 250)
                       #, tableTools=list(sSwfPath=copySWF('www',pdf=TRUE),aButtons=list('copy','print','csv','pdf'))
          )
        )
      } else {
        datatable(data = data.frame("Message" = c("No data were collected in this year")),rownames=F,
                  caption=HTML(PointTableCaption()), 
                  class="display compact", #extensions="TableTools", 
                  options=list(dom='T<"clear">t', ordering=FALSE
                               #, tableTools=list(sSwfPath=copySWF('.',pdf=TRUE),aButtons=list('copy','print','csv','pdf'))
                  ), 
                  selection="none")
      },
    server=F)
    
  output$ParkTable<- DT::renderDataTable( 
    if(nrow(BCIBase()) > 0) {
      datatable(
        data=ParkTableData(), caption=HTML(ParkTableCaption()), class="display compact", #extensions = 'TableTools',
        options=list(dom='T<"clear">t', ordering=FALSE
                     #, tableTools=list(sSwfPath=copySWF('.',pdf=TRUE),aButtons=list('copy','print','csv','pdf'))
        ), 
        selection="none")
    } else {
      datatable(data = data.frame("Message" = c("No data were collected in this year")), rownames = FALSE,
                caption=HTML(ParkTableCaption()), class="display compact", #extensions = 'TableTools',
                options=list(dom='T<"clear">t', ordering=FALSE
                             #, tableTools=list(sSwfPath=copySWF('.',pdf=TRUE),aButtons=list('copy','print','csv','pdf'))
                ), 
                selection="none")
    }
    ,
    server=F)
  
  #### Point Select in the table ####
  
  
  #### refocus the map on click and make popup ####
  observeEvent(
    input$PointTable_rows_selected,{
      RowSelect<-input$PointTable_rows_selected #shorter name for conenvience
  
      PointSelected<-getPoints(BirdData) %>% 
        group_by(Point_Name) %>% 
        filter(Point_Name==as.character(PointTableData()[[RowSelect,"Point Name"]]))
      
      #### Map Selection updates ####
      leafletProxy("BirdMap") %>% 
        setView(lng=PointSelected$Longitude,lat=PointSelected$Latitude,zoom=14)
      
      updateNavbarPage(session,inputId="MainNavBar", selected = "Map")
      
      updateRadioButtons(session, inputId="MapValues",
                         selected=ifelse(input$TableValues=="detects","individual",
                                                input$TableValues)) 
      updateSliderInput(session ,inputId="MapYear", 
                        value=ifelse(input$TableValues %in% c("individual","detects"),PointTableData()[RowSelect,"Year"],input$TableYear  ))
      updateRadioButtons(session, inputId="MapBand",selected= input$TableBand#ifelse(input$TableValues=="individual",input$TableBand,"All")
                           )
      
      
      updateRadioButtons(session, inputId="MapVisitSelect", 
          selected=if(input$TableValues =="individual") "Maximum Observed" else input$MapVisitSelect)

      
      updateRadioButtons(session,inputId="MapNames", selected=input$TableNames)
      
      updateSelectizeInput(session,inputId="MapSpecies", 
                           selected=ifelse(input$TableValues %in% c("individual","detects"), input$TableSpecies, input$MapSpecies))
      
      
      #### move to map ####
    
      
      #### Make popup ####
      leafletProxy("BirdMap") %>% clearPopups() %>% 
        addPopups(
          map=.,lat=PointSelected$Latitude, lng=PointSelected$Longitude, 
          popup=switch(input$TableValues, 
            individual=paste(collapse="<br/>", 
                paste(PointSelected$Point_Name,"<br/>"),
                paste(PointTableData() %>% filter(row_number()==RowSelect) %>% 
                  dplyr::select(starts_with("Visit")) %>% max,"detected", collapse=" ")),
                       
            richness= paste(collapse="<br/>",
                paste(PointSelected$Point_Name,':',PointTableData()[RowSelect,"Species"], "Species","<br/>","<br/>",collapse=" "),
                paste({Name<-getChecklist(BirdData,points=PointSelected$Point_Name, years=input$MapYear, band=TableBandUse(),
                                          out.style=input$MapNames)
                if(input$MapNames=="Latin") paste0("<i>",Name,"</i>") else Name},collapse="<br/>")) ,
                      
            bci=paste(sep="<br/>", PointSelected$Point_Name, paste0('BCI Value: ',PointTableData()[RowSelect,"BCI Category"]),
                paste('BCI Category: ',PointTableData()[RowSelect,"BCI Category"]) )
          )
        )
    })
 
  
  ####  Graphs Tab ####

  #### Park control for graphs ####
  output$ParkPlotSelect<-renderUI({
    selectizeInput(inputId="ParkPlot",label="Park:", choices=c("All Parks"="All", ParkList), selected="All" ) 
  })
  
  output$VisitSelect<-renderUI({
    req(input$ParkPlot)
    radioButtons(inputId="PlotVisit",label="Visit:", choices=c("All",
       as.character(seq(as.numeric(getDesign(PlotParkUse(), info= "visits")[[1]],1)))), selected="All",inline=TRUE ) 
  })
  
  output$PlotBandSelect<-renderUI({
    radioButtons(inputId = "PlotBand", label="Distance from Observer:", choices=BandChoices, inline=T)
  })
  

  PlotParkUse<-reactive({  if (input$ParkPlot=="All") BirdData else BirdData[[input$ParkPlot]] })
  PlotBandUse<-reactive({seq(as.numeric(input$PlotBand)) })
 
   PlotVisitUse<-reactive({ req(input$PlotVisit)
    if(input$PlotVisit=="All") NA else as.numeric(input$PlotVisit)
    })
   
   PlotBandOut<-reactive({
     req(input$PlotBand)
     paste0("0-",BandsAvailable %>% filter(Band==input$PlotBand) %>% pull(MaxDistance), " meters")
   })
   
  BirdPlotNames<-reactive({
    BN3<-getChecklist(object =BirdData) 
    TempNames3<-getBirdNames(object=BirdData[[1]], names=BN3, in.style="AOU", out.style=input$PlotNames)
    TempNames3[is.na(TempNames3)]<-"Needs Name"
    names(BN3)<-TempNames3
    BN3 [order(TempNames3)]
  })
  
  
  
  observeEvent(input$PlotSpecies, RV$Plot<-TRUE, ignoreInit = T)
  
  observeEvent(BirdPlotNames(), 
               handlerExpr = {
                 updateSelectizeInput(session,inputId="PlotSpecies",label="Species:", 
                                      choices=BirdPlotNames(), options = list(placeholder='Choose a species'),
                                      selected=if(RV$Plot) input$PlotSpecies else BirdPlotNames()[1])
               }
               
  )
  

  
  PlotParkName<-reactive(if (input$ParkPlot=="All") paste("All",Network,"Parks") else getParkNames(PlotParkUse(),"short" ))
  
  #### Detects Plot ####
  PlotBirdName<-reactive({
    Name<-getBirdNames(object=BirdData[[1]], names=input$PlotSpecies, in.style="AOU", out.style=input$PlotNames)
    if(input$PlotNames=="Latin") paste0("<i>",Name,"</i>") else Name})
  
  PlotDetectTitle<-reactive({paste0(PlotBirdName(),"s Detected per Point in ",PlotParkName() )})  
  
  PlotDetectCaption<-reactive({paste0("Average (mean) number of ",PlotBirdName()," detected per point in ",PlotParkName(), " at ", 
                                      PlotBandOut(),". The horizontal axis indicates the year, with the number of points monitored at each visit in parenthesis. The vertical 
          axis indicates the number of birds deteced divided by the number of points monitored. Additional birds were likely present 
          at the points, but not detected.")
  })
  
  observe({
    if(input$GraphOutputs=="Detects"){
      output$DetectsPlot <- plotly::renderPlotly({
        req(input$ParkPlot, input$PlotSpecies)
        df <- detectsPlot(object = PlotParkUse(), band = PlotBandUse(), AOU = input$PlotSpecies, visits = PlotVisitUse(),
                          max = (input$PlotVisit == "All"), plot = FALSE) %>% ungroup()
        #+ ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        plotly::plot_ly(df, 
                        hoverinfo = "text", 
                        text = ~paste0("Year: ", Year, "<br>Visit: ", visit, "<br>Mean birds per point: ", round(Mean, 2)),
                        x = ~Year, 
                        y = ~Mean, 
                        color = ~visit, 
                        colors = "Dark2", 
                        type = "scatter", 
                        mode = "lines+markers") %>%
          plotly::layout(xaxis = birdXaxis(PlotParkUse(), df$Year, PlotVisitUse()),
                         yaxis = list(title = "Mean number of birds detected per point", rangemode = "tozero"))
      })}
  })
  
  output$DetectsCaption<-renderText({
    req(input$PlotSpecies, input$ParkPlot, input$PlotBand, input$PlotVisit)
    PlotDetectCaption()
  })
  
  #### Richness Plot ####
  
  PlotRichnessTitle<-reactive({paste0("Number of Species Detected in ", PlotParkName())})
  
  PlotRichnessCaption<-reactive({paste0("Number of bird species detected during monitoring in ",PlotParkName()," at ",PlotBandOut(),
    ". The horizontal axis indicates the year, with the number of points monitored at each visit in parenthesis. The vertical axis indicates the 
    number of birds species detected during monitoring. Additional bird species were likely present at the points, but not detected.")})
  
  observe({
    if(input$GraphOutputs=="Richness"){
      output$RichnessPlot <- plotly::renderPlotly({
        req(input$ParkPlot)
        df <- richnessPlot(object = PlotParkUse(), band = PlotBandUse(), visits = PlotVisitUse(), plot = FALSE)
        # ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        plotly::plot_ly(df,
                        hoverinfo = "text", 
                        text = ~paste0("Year: ", Year, "<br>Species observed: ", Richness),
                        x = ~Year, 
                        y = ~Richness, 
                        type = "scatter", 
                        mode = "lines+markers",
                        marker = list(color = "blue"), line = list(color = "black")) %>%
          plotly::layout(xaxis = birdXaxis(PlotParkUse(), df$Year, PlotVisitUse()),
                         yaxis = list(title = "Number of Species Observed", rangemode = "tozero"))
      })
    }
  })
  
  output$RichnessCaption<-renderText({
    req(input$PlotSpecies,input$ParkPlot,input$PlotBand)
    PlotRichnessCaption()
  })
  
  
  #### BCI Plot ####
  PlotBCITitle<-reactive({paste0("Bird Community Index for ",PlotParkName())})
  
  PlotBCICaption<-reactive({paste0("Bird Community Index (BCI) for ",PlotParkName()," at ", PlotBandOut(),
      ". The horizontal axis indicates the year, with the number of points monitored at each visit in parenthesis.  
      The points on the graph denote the average (mean) BCI for points monitored during each year for the selected visits.")})
  
  output$BCICaption<-renderText({
    req(input$PlotSpecies,input$ParkPlot,input$PlotBand)
    PlotBCICaption()
  }) 
  
  observe({
    if(input$GraphOutputs=="BCI"){
      output$BCIPlot <- plotly::renderPlotly({
        withProgress(message="Calculating...  Please Wait",value=1,{
          req(input$ParkPlot)
          df <- BCIPlot(object = PlotParkUse(), band = PlotBandUse(), visits = PlotVisitUse(), plot = FALSE,
                        type = {if(Network == "NETN") "NETN_Forest_BCI" else "Cent_Appal"})
                                #    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
          cols <- RColorBrewer::brewer.pal(4, "BuGn")
          lo <- c(0, 40, 52, 60); hi <- c(40, 52, 60, 80)
          labs <- c("Low Integrity", "Medium Integrity", "High Integrity", "Highest Integrity")
          plotly::plot_ly(df, 
                          hoverinfo = "text", 
                          text = ~paste0("Year: ", Year, "<br>BCI: ", round(BCI, 1), "<br>95% CI: ", round(Low, 1), " to ", round(High, 1)),
                          x = ~Year, 
                          y = ~BCI, 
                          type = "scatter", 
                          mode = "markers", 
                          marker = list(color = "black"),
                          error_y = list(array = ~High - BCI, arrayminus = ~BCI - Low, color = "black")) %>%
            plotly::layout(xaxis = birdXaxis(PlotParkUse(), df$Year, PlotVisitUse()),
                           yaxis = list(title = "Bird Community Index (+/- 95% CI)", range = c(0, 80)),
                           shapes = lapply(1:4, function(i) list(type = "rect", xref = "paper", x0 = 0, x1 = 1, y0 = lo[i], y1 = hi[i],
                                                                 fillcolor = cols[i], line = list(width = 0), layer = "below")),
                           annotations = lapply(1:4, function(i) list(text = labs[i], xref = "paper", x = 1, y = (lo[i] + hi[i]) / 2,
                                                                      xanchor = "right", showarrow = FALSE)))
        })
      })
    }
  })
  
  #### Species Lists ####
  
  
  #### Park control for species list ####
  output$ParkListSelect<-renderUI({
    selectizeInput(inputId="ParkList",label="Park:", choices=ParkList ) 
  })
  
  ListParkUse<-reactive({  if (input$ParkList=="All") BirdData else BirdData[[input$ParkList]] })
  
  output$PointListSelect <-renderUI({
    req(input$ParkList)
    
    selectizeInput(inputId="ListPointsUse", choices=getPoints(ListParkUse())$Point_Name,
                   label="Points (optional):", multiple=TRUE, options=list(placeholder="All points", plugins=list("remove_button"))
    )
  })
  
  ListPoints<-reactive({
    if(is.null(input$ListPointsUse)) NA else input$ListPointsUse
  })
  
  
  #### Get species lists from IRMA / NPSpecies ####
  
  NPSpeciesURL<-reactive({
    req(input$ParkList)
    paste0("https://irmaservices.nps.gov/NPSpecies/v3/rest/checklist/",input$ParkList,"/birds")
  })
  
  NPSpeciesList<-reactive({
    parsed <- fromJSON(NPSpeciesURL())
    validate(need(length(parsed) > 0, "There is no National Park Species data available for this park."))
    parsed %>%
      dplyr::select(CommonNames, ScientificName,Occurrence) %>% 
      arrange(CommonNames) %>% 
      rename('Latin Name'=ScientificName, 'Common Name'=CommonNames)
  })
  
  MonitoringList<-reactive({
    req(input$ParkList)
    tibble::as_tibble(data.frame( 'Latin.Name'= getChecklist(object=BirdData[[input$ParkList]], points=ListPoints(),out.style="Latin"))) %>% 
      mutate('Common Name' = getBirdNames(object=BirdData[input$ParkList], names=Latin.Name, in.style="Latin",out.style = "common"),
          'AOU Code' = getBirdNames(object=BirdData[input$ParkList], names=Latin.Name, in.style="Latin",out.style = "AOU")) %>% 
      select(`Common Name`, 'Latin Name'= Latin.Name, `AOU Code`) %>% arrange(`Common Name`) 
  })
  
  
  output$SpeciesList<-DT::renderDataTable(server=FALSE,
    datatable(rownames=F,caption="Species List", class="display compact",selection="single",
              options=list(lengthMenu=c(10, 25, 100, 250)),
      data=switch(input$SpeciesListType,
        All=NPSpeciesList(),
        Points=MonitoringList()
      )
    ) %>% formatStyle("Latin Name", fontStyle="italic")
  )
  }) #End Shiny Server function
