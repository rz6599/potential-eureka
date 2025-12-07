# ===================== 0. 一键装包 =====================
pkg <- c("shiny", "shinydashboard", "shinyjs", "httr", "jsonlite",
         "sf", "leaflet", "DT", "ggplot2")
for (p in pkg) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
lapply(pkg, library, character.only = TRUE)

# ===================== 业务函数 =====================
search_gaode_poi <- function(key, keywords, city, radius = 0, page = 1, page_size = 20) {
  res <- httr::GET("https://restapi.amap.com/v3/place/text",
                   query = list(key = key, keywords = keywords, city = city,
                                radius = radius, page = page, offset = page_size, output = "json"))
  if (res$status_code != 200) stop("高德 API 请求失败（状态码：", res$status_code, "）")
  jsonlite::fromJSON(httr::content(res, "text"))
}

process_poi <- function(poi_data, coord_precision = 6) {
  df <- poi_data$pois
  if (is.null(df) || nrow(df) == 0) return(NULL)
  coords <- do.call(rbind, strsplit(df$location, ","))
  df$lon <- as.numeric(coords[, 1]); df$lat <- as.numeric(coords[, 2])
  gcj2wgs <- function(lon, lat) c(lon = lon - 0.0065, lat = lat - 0.006)
  wgs_coords <- t(mapply(gcj2wgs, df$lon, df$lat))
  df$wgs_lon <- round(wgs_coords[, "lon"], coord_precision)
  df$wgs_lat <- round(wgs_coords[, "lat"], coord_precision)
  sf_obj <- sf::st_as_sf(df, coords = c("wgs_lon", "wgs_lat"), crs = 4326)
  list(data = df, sf = sf_obj, count = poi_data$count)
}

get_xingtu_tiles <- function(token) list(
  影像图 = paste0("https://tiles1.geovisearth.com/base/v1/img/{z}/{x}/{y}?format=webp&tmsIds=w&token=", token),
  矢量图 = paste0("https://tiles1.geovisearth.com/base/v1/vec/{z}/{x}/{y}?format=png&tmsIds=w&token=", token),
  地形晕渲 = paste0("https://tiles1.geovisearth.com/base/v1/ter/{z}/{x}/{y}?format=webp&tmsIds=w&token=", token)
)

poi_category_stats <- function(poi_data) {
  if (is.null(poi_data)) return(NULL)
  categories <- poi_data$data$type
  if (is.null(categories)) return(data.frame(分类 = "未分类", 数量 = nrow(poi_data$data), 占比 = 100))
  stats <- as.data.frame(table(categories), stringsAsFactors = FALSE)
  colnames(stats) <- c("分类", "数量"); stats$占比 <- round(stats$数量 / sum(stats$数量) * 100, 2)
  stats[order(-stats$数量), ]
}

filter_poi <- function(poi_data, max_price = Inf, tag_filter = "") {
  if (is.null(poi_data)) return(NULL)
  df <- poi_data$data
  if ("avg_price" %in% colnames(df) && is.finite(max_price)) df <- df[df$avg_price <= max_price, ]
  if (tag_filter != "" && "tags" %in% colnames(df)) df <- df[grepl(tag_filter, df$tags, ignore.case = TRUE), ]
  sf_obj <- sf::st_as_sf(df, coords = c("wgs_lon", "wgs_lat"), crs = 4326)
  list(data = df, sf = sf_obj, count = nrow(df))
}

ui <- dashboardPage(
  dashboardHeader(title = "智能POI分析平台"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("数据搜索", tabName = "search", icon = icon("search")),
      menuItem("地图可视化", tabName = "map",   icon = icon("map")),
      menuItem("结果统计", tabName = "stats",  icon = icon("chart-bar")),
      menuItem("导出设置", tabName = "export", icon = icon("download")),
      menuItem("高级设置", tabName = "adv",    icon = icon("cogs"))   # ← 新增
    )
  ),
  dashboardBody(
    useShinyjs(),
    tags$head(tags$style(HTML(".content-wrapper{background:#f4f6f9;}"))),
    tabItems(
      # —— 原 tabItems 全部照抄 ——
      tabItem("search",
              fluidRow(
                box(width = 4, status = "primary", solidHeader = TRUE, title = "搜索参数",
                    textInput("xingtutoken", "星图地球 Token", ""),
                    textInput("gaode_key", "高德 API Key", ""),
                    textInput("keywords", "搜索关键词", "学校"),
                    textInput("city", "城市", "北京"),
                    selectInput("search_scope", "搜索范围", c("指定半径", "整个城市"), "指定半径"),
                    conditionalPanel("input.search_scope == '指定半径'",
                                     numericInput("radius", "搜索半径（米）", 1000, min = 0)),
                    numericInput("page_size", "每页数量", 20, min = 1, max = 10000),
                    checkboxInput("wgs84", "输出 WGS84 坐标（不勾选则为 GCJ02）", value = TRUE),
                    br(),
                    numericInput("min_rating", "最低评分（仅高德）", 0, 0, 5, 0.5),
                    numericInput("max_price", "最高价格（元）", Inf, min = 0),
                    textInput("tag_filter", "标签筛选", ""),
                    actionButton("filter_btn", "执行筛选", class = "btn-success"),
                    br(), br(),
                    actionButton("search_btn", "搜索 POI", class = "btn-primary")
                ),
                box(width = 8, status = "info", solidHeader = TRUE, title = "搜索结果",
                    DTOutput("poi_table")
                )
              )),
      tabItem("map",
              box(width = 12, status = "primary", solidHeader = TRUE, title = "地图可视化",
                  leafletOutput("xingtumap", height = "600px"))),
      tabItem("stats",
              box(width = 12, status = "info", solidHeader = TRUE, title = "结果统计",
                  plotOutput("category_plot"),
                  DTOutput("category_stats_table"))),
      tabItem("export",
              box(width = 6, status = "success", solidHeader = TRUE, title = "导出设置",
                  checkboxGroupInput("export_fields",
                                     "选择导出字段",
                                     choices = c("名称" = "name",
                                                 "地址" = "address",
                                                 "经度" = "wgs_lon",
                                                 "纬度" = "wgs_lat",
                                                 "类型" = "type"),
                                     selected = c("name", "address", "wgs_lon", "wgs_lat", "type")),
                  selectInput("fmt", "导出格式", c("CSV", "GeoPackage", "ESRI Shapefile")),
                  textInput("path", "导出路径", "poi_data.csv"),
                  downloadButton("download", "导出数据"),
                  hr(),
                  numericInput("coord_precision", "坐标精度（小数位）", 6, 2, 10))),
      
      # ←←← 新增高级设置面板 →→→
      tabItem("adv",
              box(width = 6, status = "warning", solidHeader = TRUE, title = "高级设置",
                  checkboxInput("auto_zoom", "自动缩放地图", value = TRUE),
                  selectInput("marker_color", "标记颜色",
                              choices = c("红" = "red", "蓝" = "blue", "绿" = "green"),
                              selected = "blue")))
    )
  )
)

server <- function(input, output, session) {
  poi_data     <- reactiveVal(NULL)
  filtered_poi <- reactiveVal(NULL)
  
  # 新增：高级设置状态
  adv_set <- reactiveValues(auto_zoom = TRUE, marker_color = "blue")
  observe({
    adv_set$auto_zoom   <- input$auto_zoom
    adv_set$marker_color <- input$marker_color
  })
  
  # —— 以下所有原有 observeEvent / output 完全不变 ——
  observeEvent(input$search_btn, {
    shinyjs::show("loading"); on.exit(shinyjs::hide("loading"))
    req(input$keywords, input$city, input$gaode_key)
    radius_val <- if (input$search_scope == "整个城市") 0 else input$radius
    tryCatch({
      res <- search_gaode_poi(input$gaode_key, input$keywords, input$city,
                              radius = radius_val, page_size = input$page_size)
      processed <- process_poi(res, input$coord_precision)
      if (is.null(processed)) {
        showModal(modalDialog(title = "提示", "未找到符合条件的 POI"))
      } else {
        poi_data(processed); filtered_poi(processed)
      }
    }, error = function(e) {
      showModal(modalDialog(title = "错误", e$message, type = "error"))
    })
  })
  
  observeEvent(input$filter_btn, {
    req(poi_data())
    filtered <- filter_poi(poi_data(),
                           max_price = if (input$max_price == Inf) 1e9 else input$max_price,
                           tag_filter = input$tag_filter)
    filtered_poi(filtered)
    showModal(modalDialog(title = "筛选完成",
                          paste("剩余 POI：", filtered$count, "条"),
                          easyClose = TRUE))
  })
  
  output$poi_table <- renderDT({
    if (is.null(filtered_poi())) return(NULL)
    datatable(filtered_poi()$data, options = list(pageLength = 20, scrollX = TRUE))
  }, server = FALSE)
  
  # 仅这里改两行：颜色和是否自动缩放
  output$xingtumap <- renderLeaflet({
    current_data <- filtered_poi()
    if (is.null(current_data) || input$xingtutoken == "") {
      return(leaflet() %>% setView(116.4, 39.9, 12))
    }
    xingtu <- get_xingtu_tiles(input$xingtutoken)
    coords <- sf::st_coordinates(current_data$sf)
    map <- leaflet(current_data$sf) %>%
      addTiles(urlTemplate = xingtu$影像图, group = "影像图") %>%
      addTiles(urlTemplate = xingtu$矢量图, group = "矢量图") %>%
      addLayersControl(baseGroups = c("影像图", "矢量图")) %>%
      addCircleMarkers(color = adv_set$marker_color,
                       popup = ~paste0("<b>", name, "</b><br>", address),
                       label = ~name)
    if (adv_set$auto_zoom && nrow(current_data$sf) > 0) {
      map <- map %>% fitBounds(min(coords[,1]), min(coords[,2]),
                               max(coords[,1]), max(coords[,2]))
    }
    map
  })
  
  output$category_stats_table <- renderDT({
    req(filtered_poi())
    datatable(poi_category_stats(filtered_poi()))
  })
  
  output$category_plot <- renderPlot({
    req(filtered_poi())
    stats <- poi_category_stats(filtered_poi())
    ggplot(stats, aes(x = reorder(分类, -数量), y = 数量, fill = 分类)) +
      geom_col() +
      labs(x = "分类", y = "数量", title = "POI 分类统计") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
      guides(fill = "none")          # 这里把 FALSE 改成 "none"
  })
  
  output$download <- downloadHandler(
    filename = function() {
      ext <- switch(input$fmt,
                    "CSV"            = ".csv",
                    "GeoPackage"     = ".gpkg",
                    "ESRI Shapefile" = ".shp")
      sub("\\.[^.]*$", ext, input$path)
    },
    content = function(file) {
      req(filtered_poi())
      df <- filtered_poi()$data
      df$type <- df$type %||% ""
      
      out <- data.frame(
        名称 = if ("name"    %in% input$export_fields) df$name                             else NA,
        地址 = if ("address" %in% input$export_fields) df$address                          else NA,
        经度 = if ("wgs_lon" %in% input$export_fields) round(df$wgs_lon, input$coord_precision) else NA,
        纬度 = if ("wgs_lat" %in% input$export_fields) round(df$wgs_lat, input$coord_precision) else NA,
        类型 = sub(".*;", "", df$type)
      )
      
      if (input$fmt == "CSV") {
        write.csv(out, file, row.names = FALSE, fileEncoding = "UTF-8")
      } else {
        sf_out <- sf::st_as_sf(out, coords = c("经度", "纬度"), crs = 4326)
        if (input$fmt == "GeoPackage") {
          sf::st_write(sf_out, file, driver = "GPKG", quiet = TRUE)
        } else {
          if (!grepl("\\.shp$", file)) file <- paste0(file, ".shp")
          sf::st_write(sf_out, file, driver = "ESRI Shapefile", quiet = TRUE)
        }
      }
    }
  )
}

# 启动应用
shinyApp(ui, server)




