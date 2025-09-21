

#library(webr)


#library(plyr)
library(readxl)
#library(openxlsx)
#library(data.table)
library(shiny)
#library(shinyAce)
#source("chooser.R")

#library(lavaan)

#library(mnormt)
#library(curl)
#library(plspm)
library(shinycssloaders)
library(shiny)
library(scales)

library(DT)
library(data.table)

library(leaflet)
library(sf)


library(ggplot2)

library(dplyr)
library(tibble)



########################################
########UI (User Interface)#############
########################################

modul_peta_ui <- function(id) {
  
  
  
  ns <- NS(id)
  
  fluidPage(
  
    
    includeHTML("home.html"),
    
  #  br(),
   # br(),
    
  
  
  tabsetPanel(  #
    
    tabPanel(title = tags$h5( tags$img(src = "upload.png", width = "20px"), 'Upload Data'),
             
             
             
             br(),
             
             
             
             
             h2("Upload Data", style="
    font-family: 'cursive';
    color: #00bfff;
    font-size:40px;
    font-weight: bold; 
    text-align:center
    
    "),
             
             
             
             
             
             br(),
             
             sidebarPanel(
               
               fileInput(ns("ambil_file_data"), "Choose .txt/.csv File",
                         accept = c(
                           "text/csv",
                           "text/comma-separated-values,text/plain",
                           ".csv")
                         
               ),
               
               
               
               radioButtons(ns("pemisah_variabel"), "Separator",
                            choices = c(Comma = ",",
                                        Semicolon = ";",
                                        Tab = "\t"),
                            selected = ",", inline = TRUE),
               
             ),
             
             
             mainPanel(
               DT::DTOutput(ns("mydata")),
               
             ),
             
             
             
             
             
             
             
             
             br()     
    ), #Akhir tabPanel Upload Data
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    tabPanel(title = tags$h5( tags$img(src = "pengaturan.png", width = "20px"), 'Pengaturan Peta'),
             
             
             br(),
             
             
             
             
             h2("Pengaturan Peta", style="
    font-family: 'cursive';
    color: #00bfff;
    font-size:40px;
    font-weight: bold; 
    text-align:center
    
    "),
             
             
             br(),
             
             verbatimTextOutput(ns("keterangan_variabel")),
             
             
             
             
             
             
             br(),
             
             fluidRow(
               column(3,
                      
                      
                      
                      h2("Posisi Nilai pada Kolom ke:", style="
    font-family: 'cursive';
    color: #0000cd;
    font-size:18px;
    font-weight: bold; 
    text-align:center
    
    "),
                      
                      
                      
                      #shinyAce::aceEditor(ns("posisi_nilai"), value="4", mode="r", theme="cobalt", height = 30),
                      
                      textAreaInput(ns("posisi_nilai"), "", value = "4", height = 30),
                      
                      
                      br()
                      
               ),
               
               column(3,
                      
                      
                      h2("Posisi Warna Klaster pada Kolom ke:", style="
    font-family: 'cursive';
    color: #0000cd;
    font-size:18px;
    font-weight: bold; 
    text-align:center
    
    "),
                      
                      #shinyAce::aceEditor(ns("posisi_warna_klaster"), value="5", mode="r", theme="cobalt", height = 30),
                      
                      textAreaInput(ns("posisi_warna_klaster"), "", value = "5", height = 30),
                      br()
                      
               ),
               
               
               column(3,
                      
                      
                      
                      h2("Posisi Warna Marker pada Kolom ke:", style="
    font-family: 'cursive';
    color: #0000cd;
    font-size:18px;
    font-weight: bold; 
    text-align:center
    
    "),
                      
                      
                      
                      #shinyAce::aceEditor(ns("posisi_warna_marker"), value="5", mode="r", theme="cobalt", height = 30),
                      
                      textAreaInput(ns("posisi_warna_marker"), "", value = "5", height = 30),
                      
                      
                      br()
                      
               ),
               
               
               column(3,
                      
                      
                      h2("Posisi Nama Provinsi pada Kolom ke:", style="
    font-family: 'cursive';
    color: #0000cd;
    font-size:18px;
    font-weight: bold; 
    text-align:center
    
    "),
                      
                      
                     # shinyAce::aceEditor(ns("posisi_nama_provinsi"), value="1", mode="r", theme="cobalt", height = 30),
                      
                      
                      textAreaInput(ns("posisi_nama_provinsi"), "", value = "1", height = 30),
                      
                      
                      
                      br()
                      
               )
               
               
             ),
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             ############Pengaturan Legend
             
             
             
             
             
             
             
             
             
             
             h2("Pengaturan Legend", style="
    font-family: 'cursive';
    color: #00bfff;
    font-size:40px;
    font-weight: bold; 
    text-align:center
    
    "),
             
             
             br(),
             
             
             
             
             
             
             br(),
             
             fluidRow(
               column(6,
                      
                      
                      
                      h2("Label", style="
    font-family: 'cursive';
    color: #0000cd;
    font-size:18px;
    font-weight: bold; 
    text-align:center
    
    "),
                      
                      
                      
                      textAreaInput(ns("label_legend"), "", value = "Rendah\nSedang\nTinggi", height = 150),
                      
                      
                      
                      
                      
                      
                      
               ),
               
               
               
               column(6,
                      
                      
                      
                      h2("Warna", style="
    font-family: 'cursive';
    color: #0000cd;
    font-size:18px;
    font-weight: bold; 
    text-align:center
    
    "),
                      
                      
                      textAreaInput(ns("warna_legend"), "", value = "yellow\norange\nred", height = 150),
                      
                      
                      
                      
                      
               )
               
               
               
             ),
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             
             br()
    ), #Akhir tabPanle pengaturan
    
    
    
    tabPanel(title = tags$h5( tags$img(src = "map.png", width = "20px"), 'Peta Anda'),
             
             
             
             
             br(),
             
             
             
             
             h2("Peta Anda", style="
    font-family: 'cursive';
    color: #00bfff;
    font-size:40px;
    font-weight: bold; 
    text-align:center
    
    "),
             
             
             br(),
             
             shinycssloaders::withSpinner(leafletOutput(ns("mymap"), width = "100%", height = "900px"  )),
             
             
             br(),       
    )
    
    
    
  ),
  
  
  
  
  
    
    
    
    
    
    br()
    
  ) #Akhir Fluidpage
  
  
} #Akhir dari modul_peta_ui

#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui











































































########################################
################Server##################
########################################



modul_peta_server <- function(input, output, session) {
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  output$mydata <- DT::renderDT({
    
    ambil_file_data <- input$ambil_file_data
    
    if(is.null(ambil_file_data))
      return(NULL)
    
    read.csv(ambil_file_data$datapath, sep = input$pemisah_variabel)
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  output$keterangan_variabel <- renderPrint({ 
    
    ambil_file_data <- input$ambil_file_data
    
    if(is.null(ambil_file_data))
      return(NULL)
    dat <- read.csv(ambil_file_data$datapath, sep = input$pemisah_variabel)
    
    
    nama_kolom <- colnames(dat)
    
    cat(sprintf("Terdapat %d Kolom Variabel.\n\n\n", length(dat)))
    
    for(i in 1 : length(dat))
    {
      
      cat(sprintf("Variabel %s pada Posisi Kolom ke-%d.\n\n", nama_kolom[i], i   ))
      
    }
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  ###########Cetak Peta
  
  
  
  
  #######Membaca Data shp provinsi Indonesia
  
  shp_peta_indonesia <- st_read("shp/prov.shp") 
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  ###########Titik Tengah Untuk Marker
  
  sf_cent <- st_centroid(shp_peta_indonesia)
  
  class(sf_cent)
  
  A = sf_cent[2]
  
  
  datakoordinat = st_coordinates(A)
  
  
  
  xlong = datakoordinat[,1]
  ylat = datakoordinat[,2]
  
  xlong = round(xlong, digits = 5)
  ylat = round(ylat, digits = 5)
  
  nama_wilayah = shp_peta_indonesia$NAME_1
  
  dframe = data.frame(xlong, ylat, nama_wilayah)
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  # print(posisi_warna_klaster)
  #  print(posisi_warna_klaster)  
  
  output$mymap <- renderLeaflet({
    
    
    
    
    ######Data
    
    ambil_file_data <- input$ambil_file_data
    
    if(is.null(ambil_file_data))
      return(NULL)
    dat <- read.csv(ambil_file_data$datapath, sep = input$pemisah_variabel)
    
    
    
    
    
    
    posisi_nilai <- input$posisi_nilai
    posisi_nilai <- unlist(posisi_nilai)
    posisi_nilai <- as.numeric(posisi_nilai)
    
    
    
    
    
    posisi_warna_klaster <- input$posisi_warna_klaster
    posisi_warna_klaster <- unlist(posisi_warna_klaster)
    posisi_warna_klaster <- as.numeric(posisi_warna_klaster)
    
    
    
    
    posisi_warna_marker <- input$posisi_warna_marker
    posisi_warna_marker <- unlist(posisi_warna_marker)
    posisi_warna_marker <- as.numeric(posisi_warna_marker)  
    
    posisi_nama_provinsi <- input$posisi_nama_provinsi
    posisi_nama_provinsi <- unlist(posisi_nama_provinsi)
    posisi_nama_provinsi <- as.numeric(posisi_nama_provinsi)
    
    
    label_legend <- read.csv(text=input$label_legend, header = FALSE, sep="", na.strings=c("","NA","."))
    label_legend = unlist(label_legend)
    label_legend = as.character(label_legend)
    #print(label_legend)
    
    
    warna_legend <- read.csv(text=input$warna_legend, header = FALSE, sep="", na.strings=c("","NA","."))
    warna_legend = unlist(warna_legend)
    warna_legend = as.character(warna_legend)
    #print(warna_legend)
    
    
    
    print(warna_legend)
    print(warna_legend)
    
    
    print(label_legend)
    print(label_legend)
    
    
    
    
    icons <- awesomeIcons(
      #icon = 'ios-close',
      #iconColor = 'black',
      library = 'ion',
      markerColor = dat[, posisi_warna_marker]
    )
    
    
    
    
    
    
    
    
    P = leaflet(shp_peta_indonesia) %>%
      addTiles() %>%  
      setView(lng = 113.921327, lat = -0.789275, zoom = 06) %>%
      addPolygons(
        color = dat[,posisi_warna_klaster],
        weight = 0.5,
        opacity = 0.5,
        dashArray = 0.5,
        fillOpacity = 0.5,
        
        
        
        
        
        highlight = highlightOptions(
          weight = 0.5,
          color = "red",
          dashArray = 0.5,
          fillOpacity = 0.5,
          bringToFront = TRUE),
        
        
        
        labelOptions = labelOptions(
          style = list("font-weight" = "normal", 
                       "padding" = "0px 0px",
                       "background-color" = "rgba(255, 0, 0, 0)",
                       "border-color" = "rgba(255, 0, 0, 0)",
                       "box-shadow" = "0px 0px rgba(0,0,0,0.25)"  ),
          "textsize" = "14px",
          "direction" = "auto"),
        
        
        
        label = paste0(dat[,posisi_nama_provinsi]),
        
        
      )%>% addLegend("bottomright", 
                     colors = warna_legend,
                     labels = label_legend,
                     title= paste0(""),
                     opacity = 1) %>% addAwesomeMarkers(
                       lng = xlong, lat = ylat, 
                       label = paste0(nama_wilayah,": ",dat[,posisi_nilai]),
                       icon = icons
                       
                     )
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
} #akhir dari modul_peta_server

#akhir dari modul_peta_server
#akhir dari modul_peta_server
#akhir dari modul_peta_server

















































































ui <- fluidPage(
  
  
  #includeHTML("intro_home.html"),
  
  
  uiOutput("modul_peta"),
  
  
  br()
  
) #Akhir dari UI











server <- function(input, output) {
  
  
  
  
  
  output$modul_peta <- renderUI({
    
    
    
    #source("module//modul_peta.R")
    callModule(module = modul_peta_server, id = "modul_peta")
    modul_peta_ui(id = "modul_peta")
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
} #Akhir dari server










shinyApp(ui, server)














