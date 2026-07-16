#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(DT)
library(shiny)
library(tidyverse)
library(readxl)
library(stringr)
library(shinythemes)
library(writexl)
library(gridExtra)
library(leaflet)



# ============================================================
# Coordinate conversion functions
# ============================================================

extract_coordinate_parts <- function(x) {
  
  if (
    length(x) != 1 ||
    is.na(x) ||
    !nzchar(trimws(as.character(x)))
  ) {
    stop("Coordinate cannot be empty.", call. = FALSE)
  }
  
  x <- toupper(trimws(as.character(x)))
  
  # Extract hemisphere letter, when supplied
  hemisphere <- regmatches(
    x,
    regexpr("[NSEW]", x)
  )
  
  if (length(hemisphere) == 0 || hemisphere == "") {
    hemisphere <- character(0)
  }
  
  # Extract all numeric components
  numbers <- regmatches(
    x,
    gregexpr(
      "[-+]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)",
      x,
      perl = TRUE
    )
  )[[1]]
  
  if (length(numbers) == 0) {
    stop("No coordinate numbers were detected.", call. = FALSE)
  }
  
  list(
    values = as.numeric(numbers),
    hemisphere = hemisphere
  )
}


parse_coordinate <- function(
    x,
    axis = c("latitude", "longitude")
) {
  
  axis <- match.arg(axis)
  
  parts <- extract_coordinate_parts(x)
  
  values <- parts$values
  hemisphere <- parts$hemisphere
  
  number_of_parts <- length(values)
  
  if (!number_of_parts %in% 1:3) {
    stop(
      paste0(
        "Expected 1, 2 or 3 numeric components, but found ",
        number_of_parts,
        "."
      ),
      call. = FALSE
    )
  }
  
  degrees <- values[1]
  
  minutes <- if (number_of_parts >= 2) {
    values[2]
  } else {
    0
  }
  
  seconds <- if (number_of_parts == 3) {
    values[3]
  } else {
    0
  }
  
  if (minutes < 0 || minutes >= 60) {
    stop(
      "Minutes must be between 0 and less than 60.",
      call. = FALSE
    )
  }
  
  if (seconds < 0 || seconds >= 60) {
    stop(
      "Seconds must be between 0 and less than 60.",
      call. = FALSE
    )
  }
  
  # Validate hemisphere letters
  if (length(hemisphere) == 1) {
    
    valid_hemispheres <- if (axis == "latitude") {
      c("N", "S")
    } else {
      c("E", "W")
    }
    
    if (!hemisphere %in% valid_hemispheres) {
      stop(
        paste0(
          hemisphere,
          " is not a valid hemisphere for ",
          axis,
          "."
        ),
        call. = FALSE
      )
    }
  }
  
  coordinate_value <- abs(degrees) +
    minutes / 60 +
    seconds / 3600
  
  # Determine sign from hemisphere or numeric sign
  if (length(hemisphere) == 1) {
    
    coordinate_sign <- if (
      hemisphere %in% c("S", "W")
    ) {
      -1
    } else {
      1
    }
    
    if (
      degrees < 0 &&
      hemisphere %in% c("N", "E")
    ) {
      stop(
        "The negative sign conflicts with the hemisphere.",
        call. = FALSE
      )
    }
    
  } else {
    
    coordinate_sign <- if (degrees < 0) -1 else 1
  }
  
  decimal_degrees <- coordinate_value * coordinate_sign
  
  coordinate_limit <- if (
    axis == "latitude"
  ) {
    90
  } else {
    180
  }
  
  if (abs(decimal_degrees) > coordinate_limit) {
    stop(
      paste0(
        axis,
        " must be between ",
        -coordinate_limit,
        " and ",
        coordinate_limit,
        " degrees."
      ),
      call. = FALSE
    )
  }
  
  decimal_degrees
}


get_hemisphere <- function(
    decimal_degrees,
    axis = c("latitude", "longitude")
) {
  
  axis <- match.arg(axis)
  
  if (axis == "latitude") {
    
    if (decimal_degrees < 0) {
      "S"
    } else {
      "N"
    }
    
  } else {
    
    if (decimal_degrees < 0) {
      "W"
    } else {
      "E"
    }
  }
}


trim_coordinate_number <- function(x, digits, pad_two = TRUE) {
  
  text <- format(
    round(x, digits),
    scientific = FALSE,
    trim = TRUE,
    nsmall = digits
  )
  
  # Remove trailing zeros and a trailing decimal point
  text <- sub("0+$", "", text)
  text <- sub("\\.$", "", text)
  
  # Keep minutes and seconds two digits before the decimal
  if (pad_two && x < 10) {
    text <- paste0("0", text)
  }
  
  text
}


convert_to_ddm <- function(
    decimal_degrees,
    axis = c("latitude", "longitude"),
    digits = 5
) {
  
  axis <- match.arg(axis)
  
  absolute_value <- abs(decimal_degrees)
  degrees <- floor(absolute_value)
  
  minutes <- round(
    (absolute_value - degrees) * 60,
    digits
  )
  
  if (minutes >= 60) {
    degrees <- degrees + 1
    minutes <- 0
  }
  
  minute_text <- trim_coordinate_number(
    minutes,
    digits = digits,
    pad_two = TRUE
  )
  
  paste0(
    degrees,
    "°",
    minute_text,
    "'",
    get_hemisphere(decimal_degrees, axis)
  )
}


convert_to_dms <- function(
    decimal_degrees,
    axis = c("latitude", "longitude"),
    digits = 6
) {
  
  axis <- match.arg(axis)
  
  absolute_value <- abs(decimal_degrees)
  degrees <- floor(absolute_value)
  
  total_minutes <- (
    absolute_value - degrees
  ) * 60
  
  minutes <- floor(total_minutes)
  
  seconds <- round(
    (total_minutes - minutes) * 60,
    digits
  )
  
  if (seconds >= 60) {
    seconds <- 0
    minutes <- minutes + 1
  }
  
  if (minutes >= 60) {
    minutes <- 0
    degrees <- degrees + 1
  }
  
  second_text <- trim_coordinate_number(
    seconds,
    digits = digits,
    pad_two = TRUE
  )
  
  paste0(
    degrees,
    "°",
    sprintf("%02d", minutes),
    "'",
    second_text,
    "\"",
    get_hemisphere(decimal_degrees, axis)
  )
}


convert_coordinates <- function(
    latitude,
    longitude
) {
  
  latitude_dd <- parse_coordinate(
    latitude,
    axis = "latitude"
  )
  
  longitude_dd <- parse_coordinate(
    longitude,
    axis = "longitude"
  )
  
  
  data.frame(
    # Latitude_DD = latitude_dd,
    # Longitude_DD = longitude_dd,
    
    Latitude_DD = format(
      latitude_dd,
      scientific = FALSE,
      trim = TRUE,
      digits = 15
    ),
    
    Longitude_DD = format(
      longitude_dd,
      scientific = FALSE,
      trim = TRUE,
      digits = 15
    ),
    
    Latitude_DDM = convert_to_ddm(
      latitude_dd,
      axis = "latitude"
    ),
    
    Longitude_DDM = convert_to_ddm(
      longitude_dd,
      axis = "longitude"
    ),
    
    Latitude_DMS = convert_to_dms(
      latitude_dd,
      axis = "latitude"
    ),
    
    Longitude_DMS = convert_to_dms(
      longitude_dd,
      axis = "longitude"
    ),
    
    check.names = FALSE
  )
}



convert_multiple_coordinates <- function(
    latitude_input,
    longitude_input
) {
  
  latitudes <- split_coordinate_input(latitude_input)
  longitudes <- split_coordinate_input(longitude_input)
  
  if (length(latitudes) == 0) {
    stop(
      "No latitude coordinates were entered.",
      call. = FALSE
    )
  }
  
  if (length(longitudes) == 0) {
    stop(
      "No longitude coordinates were entered.",
      call. = FALSE
    )
  }
  
  if (length(latitudes) != length(longitudes)) {
    stop(
      paste0(
        "The number of latitude and longitude coordinates must match. ",
        "You entered ",
        length(latitudes),
        " latitude values and ",
        length(longitudes),
        " longitude values."
      ),
      call. = FALSE
    )
  }
  
  results <- lapply(
    seq_along(latitudes),
    function(i) {
      
      convert_coordinates(
        latitude = latitudes[i],
        longitude = longitudes[i]
      )
    }
  )
  
  results <- do.call(
    rbind,
    results
  )
  
  rownames(results) <- NULL
  
  results
}



split_coordinate_input <- function(x) {
  
  # Standardise line endings
  x <- gsub("\r\n?", "\n", x)
  
  # Split coordinates by a new line or semicolon
  coordinates <- unlist(
    strsplit(
      x,
      "[\n;]+",
      perl = TRUE
    )
  )
  
  # Remove surrounding spaces
  coordinates <- trimws(coordinates)
  
  # Remove empty entries
  coordinates[nzchar(coordinates)]
}



# ============================================================
# Shiny interface
# ============================================================

ui <- fluidPage(
  
  theme = shinytheme("cerulean"),
  
  tags$div(
    style = "
      text-align: left;
      margin-top: 20px;
      margin-bottom: 10px;
    ",
    
    tags$img(
      src = "logo.png",
      height = "75px",
      alt = "Logo"
    )
  ),
  
  titlePanel("Coordinate Converter"),
  
  tags$p(
    style = "
    max-width: 900px;
    margin-top: -5px;
    margin-bottom: 5px;
    font-size: 16px;
    color: #444444;
    line-height: 1.5;
  ",
    paste(
      "Convert latitude and longitude coordinates between Decimal Degrees (DD),",
      "Degrees Decimal Minutes (DDM), and Degrees Minutes Seconds (DMS).",
      "Enter one or multiple coordinate pairs in either sytem to convert to other systems"
    )
  ),
  
  br(),
  
  tags$div(
    style = "
      margin-top: -10px;
      margin-bottom: 20px;
      font-size: 14px;
      color: #666666;
      font-style: italic;
    ",
    "by I. Miller"
  ),
  
  sidebarLayout(
    
    sidebarPanel(
      
      helpText(
        "Paste one or several coordinates into each field.",
        tags$br(),
        "Each latitude must have a corresponding longitude on the same line.",
        tags$br(),
        "You can copy and paste entire columns directly from Excel."
      ),
      
      
      textAreaInput(
        inputId = "latitude",
        label = "Latitude",
        placeholder = paste(
          "-20.30643",
          "20°18.3858'S",
          "20°18'23.148\"S",
          sep = "\n"
        ),
        rows = 8,
        width = "100%"
      ),
      
      
      textAreaInput(
        inputId = "longitude",
        label = "Longitude",
        placeholder = paste(
          "148.80449",
          "148°48.2694'E",
          "148°48'16.164\"E",
          sep = "\n"
        ),
        rows = 8,
        width = "100%"
      ),
      
      actionButton(
        inputId = "convert",
        label = "Convert",
        class = "btn-primary"
      ),
      
      br(),
      br(),
      
      selectInput(
        inputId = "download_format",
        label = "Download format",
        choices = c(
          "CSV" = "csv",
          "Excel" = "xlsx"
        ),
        selected = "csv"
      ),
      
      downloadButton(
        outputId = "download_table",
        label = "Download Table"
      ),
      
      br(),
      br(),
      
      # helpText(
      #   "Paste one or several coordinates into each field.",
      #   tags$br(),
      #   "Each latitude must have a corresponding longitude on the same line.",
      #   tags$br(),
      #   "You can copy and paste entire columns directly from Excel."
      # )
    ),
    
    mainPanel(
      
      h3("Converted coordinates"),
      
      tableOutput("conversion_table"),
      
      br(),
      
      h3("Map"),
      
      leafletOutput(
        outputId = "coordinate_map",
        height = "500px"
      )
    )
  )
)

# ============================================================
# Shiny server
# ============================================================

server <- function(input, output, session) {
  
  conversion_result <- eventReactive(
    input$convert,
    {
      
      tryCatch(
        
        # convert_coordinates(
        #   latitude = input$latitude,
        #   longitude = input$longitude
        # ),
        
        convert_multiple_coordinates(
          latitude_input = input$latitude,
          longitude_input = input$longitude
        ),
        
        error = function(e) {
          
          showNotification(
            conditionMessage(e),
            type = "error",
            duration = NULL
          )
          
          NULL
        }
      )
    },
    ignoreInit = TRUE
  )
  
  
  output$conversion_table <- renderTable({
    
    result <- conversion_result()
    
    req(result)
    
    result
    
  },
  rownames = FALSE,
  digits = 12
  )
  
  
  output$coordinate_map <- renderLeaflet({
    
    result <- conversion_result()
    
    req(result)
    
    map_data <- data.frame(
      Latitude = as.numeric(result$Latitude_DD),
      Longitude = as.numeric(result$Longitude_DD)
    )
    
    map_data <- map_data[
      is.finite(map_data$Latitude) &
        is.finite(map_data$Longitude),
      ,
      drop = FALSE
    ]
    
    req(nrow(map_data) > 0)
    
    map_data$Point <- seq_len(nrow(map_data))
    
    map_data$popup_text <- paste0(
      "<strong>Point ",
      map_data$Point,
      "</strong><br>",
      "Latitude: ",
      map_data$Latitude,
      "<br>",
      "Longitude: ",
      map_data$Longitude
    )
    
    coordinate_map <- leaflet(
      data = map_data
    ) |>
      
      addProviderTiles(
        provider = providers$Esri.WorldImagery,
        group = "Satellite"
      ) |>
      
      addProviderTiles(
        provider = providers$Esri.WorldTopoMap,
        group = "Topographic"
      ) |>
      
      addProviderTiles(
        provider = providers$OpenStreetMap,
        group = "Street map"
      ) |>
      
      addMarkers(
        lng = ~Longitude,
        lat = ~Latitude,
        label = ~paste("Point", Point),
        popup = ~popup_text,
        group = "Coordinates"
      ) |>
      
      addLayersControl(
        baseGroups = c(
          "Satellite",
          "Topographic",
          "Street map"
        ),
        overlayGroups = "Coordinates",
        options = layersControlOptions(
          collapsed = FALSE
        )
      )
    
    if (
      nrow(map_data) == 1 ||
      (
        length(unique(map_data$Latitude)) == 1 &&
        length(unique(map_data$Longitude)) == 1
      )
    ) {
      
      coordinate_map <- coordinate_map |>
        setView(
          lng = map_data$Longitude[1],
          lat = map_data$Latitude[1],
          zoom = 10
        )
      
    } else {
      
      coordinate_map <- coordinate_map |>
        fitBounds(
          lng1 = min(map_data$Longitude),
          lat1 = min(map_data$Latitude),
          lng2 = max(map_data$Longitude),
          lat2 = max(map_data$Latitude)
        )
    }
    
    coordinate_map
  })
  
  
  output$download_table <- downloadHandler(
    
    filename = function() {
      
      paste0(
        "converted_coordinates_",
        Sys.Date(),
        ".",
        input$download_format
      )
    },
    
    content = function(file) {
      
      result <- conversion_result()
      
      req(result)
      
      if (input$download_format == "csv") {
        
        write.csv(
          result,
          file = file,
          row.names = FALSE,
          na = ""
        )
        
      } else {
        
        writexl::write_xlsx(
          result,
          path = file
        )
      }
    }
  )
  
  
}


shinyApp(
  ui = ui,
  server = server
)