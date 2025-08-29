library(shiny)
library(bslib)
library(DT)
library(dplyr)
library(readr)
library(rio)

# 数据表格模块 UI
dataTableModuleUI <- function(id) {
  ns <- NS(id)
    # 主内容区域 - 数据表格
    card(full_screen = T,fill = T,
      card_header(
        div(
          style = "display: flex; justify-content: space-between; align-items: center;",
          h4("数据表格", style = "margin: 0;"),
          div(
            style = "font-size: 0.9em; color: #666;",
            textOutput(ns("data_info"))
          )
        )
      ),
      layout_sidebar(
        sidebar = sidebar(
          id = ns("table_sidebar"),
          title = "表格控制",
          position = "right",  # 右侧sidebar
          width = 280,
          open=FALSE,

          # 列选择
          div(
            style = "margin-bottom: 20px;",
            h5("选择显示列："),
            uiOutput(ns("column_selector"))
          ),

          # 下载按钮
          div(
            style = "margin-top: 20px;",
            downloadButton(
              ns("download"),
              "下载数据",
              class = "btn-primary btn-sm",
              style = "width: 100%;"
            )
          ),

          # 使用说明
          div(
            style = "margin-top: 25px; padding: 12px; background-color: #f8f9fa; border-radius: 5px; border-left: 4px solid #3498db;",
            h6("表格功能", style = "margin-top: 0; color: #3498db;"),
            tags$ul(
              style = "font-size: 0.85em; margin-bottom: 0; padding-left: 15px;",
              tags$li("使用表格顶部搜索框进行全局搜索"),
              tags$li("点击列标题进行排序"),
              tags$li("使用列顶部输入框进行列过滤"),
              tags$li("右侧可选择显示的列")
            )
          )
        ),
        DT::dataTableOutput(ns("data_table"))
      )
    )
}

# 数据表格模块 Server
dataTableModuleServer <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # 响应式数据
    current_data <- reactive({
      req(data())
      data()
    })

    # 列选择器
    output$column_selector <- renderUI({
      req(current_data())
      cols <- names(current_data())

      checkboxGroupInput(
        ns("selected_columns"),
        NULL,
        choices = setNames(cols, cols),
        selected = cols,
        inline = FALSE
      )
    })

    # 过滤后的数据（仅应用列选择）
    filtered_data <- reactive({
      data <- current_data()
      req(data)

      # 应用列选择
      if (!is.null(input$selected_columns) && length(input$selected_columns) > 0) {
        data <- data[, input$selected_columns, drop = FALSE]
      }

      data
    })

    # 数据表格 - 使用DT自带的搜索和过滤功能
    output$data_table <- DT::renderDataTable(server = FALSE,{
      req(filtered_data())

      DT::datatable(
        filtered_data(),
        options = list(
          pageLength = 10,
          #scrollX = TRUE,
          scrollY = "100%",
          scrollCollapse = TRUE,
          dom = 'Bfrtip',  # 包含搜索框和其他控件
          buttons = c('copy', 'excel', 'pdf','colvis'),  # 额外的导出按钮

          compact = TRUE,
          autoWidth = TRUE,
          columnDefs = list(
            list(width = "300px", targets = 0)
            #list(className = 'dt-center', targets = "_all")
          ),
          searchHighlight = TRUE,  # 高亮搜索结果
          stateSave = TRUE,  # 保存表格状态
          colReorder = TRUE
          #scroller = TRUE
        ),
        fillContainer = TRUE,
        filter = 'top',  # 在列顶部显示过滤器
        class = "compact hover row-border stripe",
        rownames = FALSE,
        extensions = c('Buttons', 'ColReorder','Scroller')  # 启用按钮和列重排序
      )
    })

    # 数据信息
    output$data_info <- renderText({
      req(filtered_data())
      paste0("共 ", nrow(filtered_data()), " 行 × ", ncol(filtered_data()), " 列")
    })

    # 下载处理
    output$download <- downloadHandler(
      filename = function() {
        paste0("data_", Sys.Date(), ".csv")
      },
      content = function(file) {
        write.csv(filtered_data(), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
  })
}

# 解析配置文件并初始化choices
config <- import('config.json')
initial_choices <- setNames(config$name, config$name)

# 主应用 UI
ui <- page_sidebar(
  title = "Data View",
  theme = bs_theme(
    version = 5,
    bootswatch = "spacelab",
  ),
  tags$head(
    tags$style(HTML("
      #main_content {
        display: flex;
        flex-direction: column;
        height: calc(100vh - 60px); /* 留出顶部空间（标题栏等），按需调整 */
      }
      #main_content .card {
        flex: 1 1 auto;
        display: flex;
        flex-direction: column;
      }
      #main_content .card .card-body,
      #main_content .card .bslib-layout-sidebar {
        flex: 1 1 auto;
        display: flex;
        flex-direction: column;
      }
      #main_content .dataTables_wrapper {
        flex: 1 1 auto;
        overflow: auto;
      }
    "))
  ),
  sidebar = sidebar(
    width = 250,
    radioButtons(
      "selected_dataset",
      "选择数据集：",
      choices = initial_choices,
      selected = character(0)
    )
  ),

  # 主内容区域
  div(
    id = "main_content",
    conditionalPanel(
      condition = "input.selected_dataset == null || input.selected_dataset == ''",
      card(
        card_header("欢迎使用 GitHub CSV 数据浏览器"),
        card_body(
          div(
            style = "text-align: center; padding: 50px;",
            h3("请从左侧选择一个数据集开始", style = "color: #666;"),
            p("选择数据集后，将显示交互式数据表格，支持搜索、排序、过滤等功能", style = "color: #999;")
          )
        )
      )
    ),

    conditionalPanel(
      condition = "input.selected_dataset != null && input.selected_dataset != ''",
      dataTableModuleUI("data_module")
    )
  )
)

# 主应用 Server
server <- function(input, output, session) {
  # 响应式数据加载
  dataset <- reactive({
    req(input$selected_dataset)

    meta_info<-as.list(config[config$name==input$selected_dataset,])

    url<-if_else(meta_info$local,paste0('./',meta_info$data),meta_info$data)
    print(url)

    if (is.null(url)) return(NULL)

    # 显示加载提示
    showNotification("正在加载数据...", type = "message", duration = 2)

    tryCatch({
      data <- read_csv(url)
      showNotification("数据加载成功！", type = "default", duration = 2)
      print(data)
      return(data)
    }, error = function(e) {
      showNotification(paste("数据加载失败:", e$message), type = "error", duration = 5)
      return(NULL)
    })
  })

  # 调用数据表格模块
  dataTableModuleServer("data_module", dataset)
}

# 运行应用
shinyApp(ui = ui, server = server)
