if (!exists("archr_palettes", inherits = TRUE)) {
  archr_palettes <- get("ArchRPalettes", envir = asNamespace("ArchR"))
}
if (!exists("archr_palette_choices", inherits = TRUE)) {
  archr_palette_choices <- setNames(names(archr_palettes), names(archr_palettes))
}

# -----------------------------
# 5) UI
# -----------------------------
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { font-size: 16px; }
      .tabbable > .nav > li > a { font-size: 18px; font-weight: 600; }
      .tabbable > .nav > li > a { color: #000000 !important; }
      .tabbable > .nav > li.active > a,
      .tabbable > .nav > li.active > a:hover,
      .tabbable > .nav > li.active > a:focus {
        color: #000000 !important;
      }
      .sidebar-compact .form-group { margin-bottom: 8px; }
      .sidebar-compact .control-label { font-size: 15px; margin-bottom: 5px; font-weight: 600; }
      .sidebar-compact .form-control { height: 38px; padding: 6px 10px; font-size: 15px; }
      .sidebar-compact .selectize-input { min-height: 38px; padding: 6px 10px; font-size: 15px; }
      .sidebar-compact .selectize-control,
      .sidebar-compact .selectize-dropdown,
      .sidebar-compact .selectize-dropdown-content {
        background: #ffffff !important;
        opacity: 1 !important;
      }
      .sidebar-compact .selectize-dropdown {
        z-index: 3000;
        border: 1px solid #cfcfcf;
        box-shadow: 0 8px 18px rgba(0, 0, 0, 0.16);
      }
      .sidebar-compact .selectize-dropdown .option,
      .sidebar-compact .selectize-dropdown .optgroup-header,
      .sidebar-compact .selectize-dropdown [data-selectable] {
        background: #ffffff !important;
        color: #222222 !important;
      }
      .sidebar-compact .selectize-dropdown .active,
      .sidebar-compact .selectize-dropdown .selected {
        background: #eef4ff !important;
        color: #111111 !important;
      }
      .sidebar-compact #track_gene + .selectize-control .selectize-input,
      .sidebar-compact #track_gene + .selectize-control .selectize-input input,
      .sidebar-compact #track_gene + .selectize-control .item,
      .sidebar-compact #track_gene + .selectize-control .option {
        font-family: Arial, sans-serif;
        font-size: 14px;
      }
      .sidebar-compact #track_gene + .selectize-control .selectize-dropdown {
        min-width: 440px !important;
        max-height: 360px;
        z-index: 3000;
        background: #ffffff !important;
        opacity: 1 !important;
        border: 1px solid #cfcfcf;
        box-shadow: 0 8px 18px rgba(0, 0, 0, 0.16);
      }
      .sidebar-compact #track_gene + .selectize-control .selectize-dropdown-content {
        max-height: 340px;
        background: #ffffff !important;
      }
      .sidebar-compact #track_gene + .selectize-control .option {
        background: #ffffff !important;
        color: #222222;
        line-height: 1.45;
        padding: 8px 12px;
      }
      .sidebar-compact #track_gene + .selectize-control .active {
        background: #eef4ff !important;
        color: #111111;
      }
      .sidebar-compact .btn { padding: 7px 12px; font-size: 14px; }
      .sidebar-compact .btn-block { width: 100%; }
      .sidebar-compact .shiny-input-container { width: 100%; }
      .sidebar-compact .checkbox { margin-top: 5px; margin-bottom: 5px; font-size: 15px; }
      .sidebar-compact .checkbox-group-buttons .btn { margin-right: 8px; margin-bottom: 8px; }
      .sidebar-compact .irs--shiny { margin-top: 2px; margin-bottom: 8px; }
      .controls-top {
        margin-bottom: 12px;
        padding-bottom: 10px;
        border-bottom: 1px solid #e5e5e5;
      }
      .controls-top .row {
        text-align: center;
      }
      .controls-top [class*='col-'] {
        float: none;
        display: inline-block;
        vertical-align: top;
        text-align: left;
      }
      .subset-toggle {
        width: 100%;
        margin-bottom: 8px;
        min-height: 38px;
        padding: 6px 10px;
        border: 2px solid #222;
        border-radius: 10px;
        background: #ffffff !important;
        color: #333;
        font-size: 15px;
        font-weight: 600;
        line-height: 1.15;
        white-space: normal;
        overflow-wrap: anywhere;
        word-break: normal;
        text-align: center;
      }
      .subset-panel-title { margin-top: 0; margin-bottom: 8px; font-weight: 700; font-size: 18px; }
      .subset-help { margin-bottom: 8px; }
      .subset-panel-compact .subset-panel-title { font-size: 14px; margin-bottom: 4px; }
      .subset-panel-compact .checkbox { font-size: 13px; margin-top: 2px; margin-bottom: 2px; }
      .subset-panel-compact .checkbox-group-buttons .btn { font-size: 12px; padding: 5px 8px; }
      .subset-toggle-compact {
        width: auto;
        min-height: 30px;
        padding: 4px 10px;
        font-size: 15px;
        margin-bottom: 4px;
        display: inline-block;
      }
      .subset-toggle-inline-large {
        min-height: 34px;
        padding: 6px 12px;
        font-size: 15px;
        margin-bottom: 6px;
      }
      .subset-panel-large .checkbox {
        font-size: 15px;
        margin-top: 3px;
        margin-bottom: 3px;
      }
      .subset-panel-large .checkbox-group-buttons .btn {
        font-size: 14px;
        padding: 6px 10px;
      }
      .subset-panel-large .form-control,
      .subset-panel-large .selectize-input,
      .subset-panel-large .selectize-dropdown,
      .subset-panel-large .selectize-dropdown .option,
      .subset-panel-large .item {
        font-size: 15px;
      }
      .inline-toggle-panel { margin-bottom: 6px; }
      .cellinfo-side-panel {
        background: #ffffff;
        opacity: 1 !important;
        border: 1px solid #d9d9d9;
        border-radius: 10px;
        padding: 10px;
        margin-bottom: 10px;
        box-shadow: 0 2px 8px rgba(0, 0, 0, 0.06);
      }
      .panel-footnote {
        margin-top: 18px;
        padding-top: 8px;
        font-size: 18px;
        color: #333333;
        line-height: 1.25;
        font-style: italic;
      }
      .aligned-choice-group .radio,
      .aligned-choice-group .checkbox {
        margin-top: 6px;
        margin-bottom: 6px;
      }
      .aligned-choice-group .radio label,
      .aligned-choice-group .checkbox label {
        display: flex;
        align-items: center;
        gap: 10px;
        padding-left: 0;
      }
      .aligned-choice-group .radio input[type='radio'],
      .aligned-choice-group .checkbox input[type='checkbox'] {
        position: static;
        margin: 0;
      }
      .aligned-choice-group .shiny-options-group {
        margin-left: 0;
      }
      .group-order-panel {
        margin-top: 8px;
        margin-bottom: 10px;
      }
      .group-order-helper {
        margin-bottom: 6px;
        font-size: 13px;
        color: #666666;
      }
      .group-order-buttons {
        display: grid;
        grid-template-columns: repeat(2, minmax(0, 1fr));
        gap: 6px;
        margin-top: 6px;
      }
      .group-order-buttons .btn {
        width: 100%;
      }
      details.download-details > summary {
        list-style: none;
      }
      details.download-details > summary::-webkit-details-marker {
        display: none;
      }
      .download-summary {
        cursor: pointer;
        margin-top: 4px;
        font-size: 15px;
      }
      .download-panel {
        margin-top: 10px;
      }
      .upload-card {
        background: #faf8f2;
        border: 1px solid #d8d0c2;
        border-radius: 14px;
        padding: 18px;
        margin-bottom: 16px;
      }
      .upload-card h4 {
        margin-top: 0;
        margin-bottom: 8px;
      }
      .upload-help {
        font-size: 15px;
        color: #444444;
      }
      .source-badge {
        display: inline-block;
        padding: 6px 10px;
        border-radius: 999px;
        background: #1f4b3a;
        color: #ffffff;
        font-weight: 600;
        margin-bottom: 12px;
      }
    "))
  ),
  tabsetPanel(
    tabPanel(
      "CellInfo by FeatureExpr",

      div(
        class = "sidebar-compact",
        h3("Cell information vs Feature Expression on reduced dimensions"),
        p(
          "In this tab, users can visualize both cell information and feature expression side-by-side on UMAP"
        )
      ),

      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectInput("color_by", "Cell Information:",
                      choices = NULL),
          selectInput("matrix_type", "Feature matrix:",
                      choices = c("Gene Score Matrix" = "GeneScore", "Motif Matrix" = "Motif", "Peak Matrix" = "Peak"),
                      selected = "Motif"),
          uiOutput("feature_selector"),
          actionButton("toggle_subset", "Subset cells", class = "subset-toggle"),
          uiOutput("subset_controls"),
          actionButton("toggle_graphics_cellfeature", "Graphic controls", class = "subset-toggle"),
          uiOutput("graphics_controls_cellfeature"),
          numericInput("cellfeature_plot_height_input", "plot height\n(pixels):",
                       value = 520, min = 250, max = 2400, step = 25),
          numericInput("cellfeature_plot_width_input", "plot width\n(pixels):",
                       value = 620, min = 250, max = 2400, step = 25),
          actionButton("update_cellfeature_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width", "Width",
                           value = 7, min = 3, max = 20, step = 0.5),
              numericInput("dl_height", "Height",
                           value = 6, min = 3, max = 20, step = 0.5),
              numericInput("dl_dpi", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_cellinfo", "Download CellInfo plot"),
              downloadButton("download_feature", "Download Feature plot")
            )
          )
        ),
        column(
          width = 10,
          fluidRow(
            column(
              width = 6,
              fluidRow(
                column(6, h4("CellInfo")),
                column(
                  6,
                  div(
                    style = "text-align: right;",
                    actionButton("toggle_cellinfo_palette", "Color scheme", class = "subset-toggle subset-toggle-compact subset-toggle-inline-large")
                  ),
                  div(class = "subset-panel-large inline-toggle-panel", uiOutput("cellinfo_palette_controls"))
                )
              )
            ),
            column(
              width = 6,
              h4("FeatureExpr")
            )
          ),
          fluidRow(
            column(
              width = 6,
              uiOutput("umap_cellinfo_ui")
            ),
            column(
              width = 6,
              uiOutput("umap_feature_ui")
            )
          )
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "CellInfo by CellInfo",

      div(
        class = "sidebar-compact",
        h3("Cell information vs cell information on dimension reduction"),
        p("In this tab, users can visualise two cell informations side-by-side on low-dimensional representations.")
      ),

      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectInput("color_by_1", "Cell information 1:",
                      choices = NULL),
          selectInput("color_by_2", "Cell information 2:",
                      choices = NULL),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Highlight cells"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("highlight_by_cellinfo", "Cell information:",
                          choices = NULL),
              uiOutput("highlight_groups_cellinfo")
            )
          ),
          actionButton("toggle_graphics_cellinfo", "Graphic controls", class = "subset-toggle"),
          uiOutput("graphics_controls_cellinfo"),
          numericInput("cellinfo_plot_height_input", "plot height\n(pixels):",
                       value = 520, min = 250, max = 2400, step = 25),
          numericInput("cellinfo_plot_width_input", "plot width\n(pixels):",
                       value = 620, min = 250, max = 2400, step = 25),
          actionButton("update_cellinfo_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_cellinfo", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width_cellinfo", "Width",
                           value = 7, min = 3, max = 20, step = 0.5),
              numericInput("dl_height_cellinfo", "Height",
                           value = 6, min = 3, max = 20, step = 0.5),
              numericInput("dl_dpi_cellinfo", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_cellinfo_1", "Download Cell information 1 plot"),
              downloadButton("download_cellinfo_2", "Download Cell information 2 plot")
            )
          )
        ),
        column(
          width = 10,
          fluidRow(
            column(
              width = 6,
              h4("Cell information 1"),
              fluidRow(
                column(
                  width = 9,
                  uiOutput("umap_cellinfo_1_ui")
                ),
                column(
                  width = 3,
                  class = "sidebar-compact",
                  actionButton("toggle_subset_cellinfo_1", "Subset cells", class = "subset-toggle subset-toggle-compact subset-toggle-inline-large"),
                  uiOutput("subset_controls_cellinfo_1"),
                  actionButton("toggle_cellinfo_palette_1", "Color scheme", class = "subset-toggle subset-toggle-compact subset-toggle-inline-large"),
                  uiOutput("cellinfo_palette_controls_1")
                )
              )
            ),
            column(
              width = 6,
              h4("Cell information 2"),
              fluidRow(
                column(
                  width = 9,
                  uiOutput("umap_cellinfo_2_ui")
                ),
                column(
                  width = 3,
                  class = "sidebar-compact",
                  actionButton("toggle_subset_cellinfo_2", "Subset cells", class = "subset-toggle subset-toggle-compact subset-toggle-inline-large"),
                  uiOutput("subset_controls_cellinfo_2"),
                  actionButton("toggle_cellinfo_palette_2", "Color scheme", class = "subset-toggle subset-toggle-compact subset-toggle-inline-large"),
                  uiOutput("cellinfo_palette_controls_2")
                )
              )
            )
          )
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Feature Coexpression",

      div(
        class = "sidebar-compact",
        h3("Coexpression of two features on reduced dimensions"),
        p("Visualise coexpression of two features on the UMAP embedding using blended colors.")
      ),
      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          h4("Assay Expression"),
          uiOutput("feature_selector_coexpr_1"),
          uiOutput("feature_selector_coexpr_2"),
          hr(),
          selectInput("matrix_type_coexpr", "Assay:",
                      choices = c("Gene Score Matrix" = "GeneScore", "Motif Matrix" = "Motif", "Peak Matrix" = "Peak"),
                      selected = "Motif"),
          sliderInput("pt_size_coexpr", "Point size", min = 0.2, max = 2.5, value = 0.65, step = 0.1),
          numericInput("coexpr_plot_height_input", "plot height\n(pixels):",
                       value = 600, min = 250, max = 2400, step = 25),
          numericInput("coexpr_plot_width_input", "plot width\n(pixels):",
                       value = 800, min = 250, max = 2400, step = 25),
          actionButton("update_coexpr_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_coexpr", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "png"),
              numericInput("dl_width_coexpr", "Width",
                           value = 8, min = 3, max = 20, step = 0.5),
              numericInput("dl_height_coexpr", "Height",
                           value = 8, min = 3, max = 20, step = 0.5),
              numericInput("dl_dpi_coexpr", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_coexpression_plot", "Download Coexpression Plot")
            )
          )
        ),
        column(
          width = 7,
          div(
            style = "text-align: right;",
            actionButton("toggle_subset_coexpr", "Subset cells", class = "subset-toggle subset-toggle-compact subset-toggle-inline-large")
          ),
          div(
            style = "max-width: 320px; margin-left: auto;",
            uiOutput("subset_controls_coexpr")
          ),
          uiOutput("coexpression_plot_ui")
        ),
        column(
          width = 3,
          class = "sidebar-compact",
          plotOutput("coexpression_legend", height = 280),
          hr(),
          h3("Cell numbers"),
          tableOutput("coexpression_summary_table")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Violinplot / Boxplot",

      div(
        class = "sidebar-compact",
        h3("Cell information / assay expression violin plot / box plot"),
        p("In this tab, users can visualize assay expression or continuous cell information across groups of cells.")
      ),

      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectInput("violin_x_by", "Group by",
                      choices = NULL),
          uiOutput("violin_y_selector_ui"),
          selectInput("violin_y_type", "Types of Data",
                      choices = c("Cell Information" = "cellinfo", "Feature Matrix" = "feature"),
                      selected = "cellinfo"),
          conditionalPanel(
            condition = "input.violin_y_type == 'feature'",
            selectInput("matrix_type_violin", "Feature matrix:",
                        choices = c("Gene Score Matrix" = "GeneScore", "Motif Matrix" = "Motif", "Peak Matrix" = "Peak"),
                        selected = "GeneScore"),
            uiOutput("feature_selector_violin")
          ),
          radioButtons("violin_plot_type", "Plot type:",
                       choices = c("violin", "boxplot"),
                       selected = "violin",
                       inline = TRUE),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Group order"),
            div(
              class = "sidebar-compact download-panel",
              uiOutput("violin_group_order_ui")
            )
          ),
          checkboxInput("violin_show_points", "Show data points", FALSE),
          checkboxInput("violin_flip", "Swap x/y axis", FALSE),
          actionButton("toggle_subset_violin", "Subset cells", class = "subset-toggle"),
          uiOutput("subset_controls_violin"),
          fluidRow(
            column(
              width = 6,
              numericInput("violin_plot_height_input", "plot height\n(pixels):",
                           value = 800, min = 250, max = 2400, step = 25)
            ),
            column(
              width = 6,
              numericInput("violin_plot_width_input", "plot width\n(pixels):",
                           value = 1200, min = 300, max = 3200, step = 25)
            )
          ),
          actionButton("update_violin_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_violin", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width_violin", "Width",
                           value = 10, min = 4, max = 24, step = 0.5),
              numericInput("dl_height_violin", "Height",
                           value = 7, min = 4, max = 24, step = 0.5),
              numericInput("dl_dpi_violin", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_violin_plot", "Download Violin / Boxplot")
            )
          )
        ),
        column(
          width = 10,
          uiOutput("violin_plot_ui")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Proportion plot",

      div(
        class = "sidebar-compact",
        h3("Proportion / cell numbers across different cell information"),
        p("In this tab, users can visualize the composition of single cells based on one discrete cell information across another discrete cell information.")
      ),

      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectInput("prop_x_by", "Cell information to plot (X-axis):",
                      choices = NULL),
          selectInput("prop_fill_by", "Cell information to group / colour by:",
                      choices = NULL),
          div(
            class = "aligned-choice-group",
            radioButtons("prop_value_type", "Plot value:",
                         choices = c("Proportion" = "proportion", "CellNumbers" = "count"),
                         selected = "proportion",
                         inline = FALSE),
            checkboxInput("prop_flip", "Swap x/y axis", FALSE)
          ),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Group order"),
            div(
              class = "sidebar-compact download-panel",
              uiOutput("prop_group_order_ui"),
              uiOutput("prop_fill_order_ui")
            )
          ),
          actionButton("toggle_subset_prop", "Subset cells", class = "subset-toggle"),
          uiOutput("subset_controls_prop"),
          fluidRow(
            column(
              width = 6,
              numericInput("prop_plot_height_input", "plot height\n(pixels):",
                           value = 800, min = 250, max = 2400, step = 25)
            ),
            column(
              width = 6,
              numericInput("prop_plot_width_input", "plot width\n(pixels):",
                           value = 1200, min = 300, max = 3200, step = 25)
            )
          ),
          actionButton("update_prop_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_prop", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width_prop", "Width",
                           value = 10, min = 4, max = 24, step = 0.5),
              numericInput("dl_height_prop", "Height",
                           value = 7, min = 4, max = 24, step = 0.5),
              numericInput("dl_dpi_prop", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_prop_plot", "Download Proportion Plot")
            )
          )
        ),
        column(
          width = 10,
          uiOutput("prop_plot_ui")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Bubbleplot / Heatmap",

      div(
        class = "sidebar-compact",
        h3("Feature expression bubbleplot / heatmap"),
        p("In this tab, users can visualize the feature expression pattern of multiple features grouped by categorical cell information.")
      ),

      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectizeInput(
            "motif_feature_select",
            "Feature:",
            choices = NULL,
            selected = NULL,
            multiple = FALSE,
            options = list(
              maxOptions = 2000,
              openOnFocus = TRUE,
              preload = TRUE,
              placeholder = "Scroll or search features"
            )
          ),
          actionButton("add_motif_feature", "Add selected feature", class = "subset-toggle"),
          textAreaInput(
            "motif_list",
            "List of feature names (max 50; separate by comma, semicolon, or newline):",
            value = "",
            rows = 5,
            placeholder = "Feature1, Feature2, Feature3"
          ),
          selectInput("matrix_type_motif", "Feature matrix:",
                      choices = c("Gene Score Matrix" = "GeneScore", "Motif Matrix" = "Motif", "Peak Matrix" = "Peak"),
                      selected = "Motif"),
          selectInput("group_by_motif", "Group by:",
                      choices = NULL),
          selectInput("motif_palette", "Color scheme:",
                      choices = archr_palette_choices,
                      selected = "coolwarm"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Group order"),
            div(
              class = "sidebar-compact download-panel",
              uiOutput("motif_group_order_ui")
            )
          ),
          radioButtons("motif_plot_type", "Plot type:",
                       choices = c("Bubbleplot" = "bubble", "Heatmap" = "heatmap"),
                       selected = "bubble",
                       inline = TRUE),
          checkboxGroupInput("cluster_motif_tree", "Add cluster tree:",
                             choices = c("Row" = "row", "Column" = "column"),
                             selected = character(0)),
          sliderInput("motif_point_max", "Bubble size", min = 2, max = 14, value = 8, step = 1),
          checkboxInput("scale_motif_expr", "Scale expression", TRUE),
          checkboxInput("swap_motif_axes", "Swap x/y axis", FALSE),
          actionButton("toggle_subset_motif", "Subset cells", class = "subset-toggle"),
          uiOutput("subset_controls_motif"),
          numericInput("motif_plot_height_input", "plot height\n(pixels):",
                       value = 800, min = 250, max = 2400, step = 25),
          numericInput("motif_plot_width_input", "plot width\n(pixels):",
                       value = 1200, min = 300, max = 3200, step = 25),
          actionButton("update_motif_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_motif", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width_motif", "Width",
                           value = 10, min = 4, max = 24, step = 0.5),
              numericInput("dl_height_motif", "Height",
                           value = 7, min = 4, max = 24, step = 0.5),
              numericInput("dl_dpi_motif", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_motif_summary", "Download motif summary plot")
            )
          )
        ),
        column(
          width = 10,
          uiOutput("motif_summary_plot_ui")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Trackplot",

      div(
        class = "sidebar-compact",
        h3("Track plot"),
        p("Visualise open chromatin signal across a selected locus using precomputed BigWig tracks and gene annotations.")
      ),
      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectizeInput("track_gene", "Gene name:",
                         choices = NULL,
                         selected = NULL,
                         multiple = TRUE,
                         options = list(maxOptions = 2000, plugins = list("remove_button"))),
          fluidRow(
            column(
              width = 6,
              numericInput("track_extend_left", "Extend left by:",
                           value = 50000, min = 0, step = 1000)
            ),
            column(
              width = 6,
              numericInput("track_extend_right", "Extend right by:",
                           value = 50000, min = 0, step = 1000)
            )
          ),
          fluidRow(
            column(
              width = 6,
              numericInput("track_bins", "Signal bins:",
                           value = 500, min = 100, max = 3000, step = 50)
            ),
            column(
              width = 6,
              checkboxInput("track_fill_tracks", "Fill tracks", value = TRUE)
            )
          ),
          fluidRow(
            column(
              width = 6,
              actionButton("toggle_subset_track", "Subset cells", class = "subset-toggle")
            ),
            column(
              width = 6,
              actionButton("update_track_view", "Update View", class = "subset-toggle")
            )
          ),
          fluidRow(
            column(
              width = 6,
              numericInput("track_plot_height_input", "plot height\n(pixels):",
                           value = 600, min = 250, max = 2400, step = 25)
            ),
            column(
              width = 6,
              numericInput("track_plot_width_input", "plot width\n(pixels):",
                           value = 1400, min = 300, max = 4000, step = 25)
            )
          ),
          actionButton("toggle_graphics_track", "Graphic controls", class = "subset-toggle"),
          uiOutput("graphics_controls_track"),
          uiOutput("subset_controls_track"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_track", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width_track", "Width",
                           value = 12, min = 4, max = 30, step = 0.5),
              numericInput("dl_height_track", "Height",
                           value = 12, min = 4, max = 30, step = 0.5),
              numericInput("dl_dpi_track", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_track_plot", "Download Track Plot")
            )
          )
        ),
        column(
          width = 10,
          class = "sidebar-compact",
          uiOutput("track_region_summary"),
          uiOutput("track_plot_ui")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Ridge Plot",

      div(
        class = "sidebar-compact",
        h3("Motif ridge plot"),
        p("Visualise the distribution of selected features across groups in a single combined ridge-style figure.")
      ),
      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectizeInput("ridge_motif_select", "Select motif to add:",
                         choices = NULL,
                         selected = NULL,
                         multiple = FALSE,
                         options = list(
                           maxOptions = 2000,
                           placeholder = "Type to search motif"
                         )),
          actionButton("add_ridge_motif", "Add selected motif", class = "subset-toggle"),
          textAreaInput(
            "ridge_list",
            "List of feature names (max 12; separate by comma, semicolon, or newline):",
            value = "",
            rows = 5,
            placeholder = "Feature1, Feature2, Feature3"
          ),
          selectInput("group_by_ridge", "Group by:",
                      choices = NULL),
          actionButton("toggle_subset_ridge", "Subset cells", class = "subset-toggle"),
          uiOutput("subset_controls_ridge"),
          fluidRow(
            column(
              width = 6,
              numericInput("ridge_plot_height_input", "plot height\n(pixels):",
                           value = 800, min = 250, max = 2400, step = 25)
            ),
            column(
              width = 6,
              numericInput("ridge_plot_width_input", "plot width\n(pixels):",
                           value = 1200, min = 300, max = 3600, step = 25)
            )
          ),
          actionButton("update_ridge_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_ridge", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width_ridge", "Width",
                           value = 12, min = 4, max = 30, step = 0.5),
              numericInput("dl_height_ridge", "Height",
                           value = 8, min = 4, max = 24, step = 0.5),
              numericInput("dl_dpi_ridge", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_ridge_plot", "Download Ridge Plot")
            )
          )
        ),
        column(
          width = 10,
          uiOutput("ridge_plot_ui")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    ),
    tabPanel(
      "Volcano Plot",

      div(
        class = "sidebar-compact",
        h3("Volcano plot"),
        p("Compare two selected groups and highlight differentially enriched features from the chosen matrix.")
      ),
      fluidRow(
        column(
          width = 2,
          class = "sidebar-compact",
          selectInput("matrix_type_volcano", "Feature matrix:",
                      choices = c("Gene Score Matrix" = "GeneScore", "Motif Matrix" = "Motif"),
                      selected = "Motif"),
          selectInput("group_by_volcano", "Group by:",
                      choices = NULL),
          selectInput("volcano_group_1", "Group 1:",
                      choices = NULL),
          selectInput("volcano_group_2", "Group 2:",
                      choices = NULL),
          actionButton("toggle_subset_volcano", "Subset cells", class = "subset-toggle"),
          uiOutput("subset_controls_volcano"),
          numericInput("volcano_fc_cutoff", "log2 fold-change cutoff",
                       value = 0.5, min = 0, max = 5, step = 0.1),
          numericInput("volcano_fdr_cutoff", "Adjusted p-value cutoff",
                       value = 0.05, min = 0.0001, max = 1, step = 0.01),
          checkboxInput("volcano_enable_memory_saving", "Enable downsample mode", FALSE),
          conditionalPanel(
            condition = "input.volcano_enable_memory_saving",
            numericInput("volcano_max_cells_per_group", "Max cells per group (0 = all)",
                         value = 2000, min = 0, max = 50000, step = 100),
            numericInput("volcano_min_pct_diff", "Min detection fraction in either group",
                         value = 0.02, min = 0, max = 1, step = 0.01),
            numericInput("volcano_min_abs_log2_fc_prefilter", "Min abs log2FC prefilter",
                         value = 0.1, min = 0, max = 5, step = 0.05),
            numericInput("volcano_test_chunk_size", "Test chunk size",
                         value = 1000, min = 100, max = 10000, step = 100)
          ),
          fluidRow(
            column(
              width = 6,
              numericInput("volcano_plot_height_input", "plot height\n(pixels):",
                           value = 800, min = 250, max = 2400, step = 25)
            ),
            column(
              width = 6,
              numericInput("volcano_plot_width_input", "plot width\n(pixels):",
                           value = 1200, min = 300, max = 3600, step = 25)
            )
          ),
          actionButton("update_volcano_view", "Update View", class = "subset-toggle"),
          tags$details(
            class = "download-details",
            tags$summary(class = "subset-toggle download-summary", "Download options"),
            div(
              class = "sidebar-compact download-panel",
              selectInput("dl_format_volcano", "Format:",
                          choices = c("PDF" = "pdf", "PNG" = "png"),
                          selected = "pdf"),
              numericInput("dl_width_volcano", "Width",
                           value = 10, min = 4, max = 30, step = 0.5),
              numericInput("dl_height_volcano", "Height",
                           value = 8, min = 4, max = 24, step = 0.5),
              numericInput("dl_dpi_volcano", "DPI",
                           value = 300, min = 72, max = 600, step = 50),
              downloadButton("download_volcano_plot", "Download Volcano Plot")
            )
          )
        ),
        column(
          width = 10,
          uiOutput("volcano_plot_ui")
        )
      ),
      div(class = "panel-footnote", "Designed by ZZ -- Rai Lab")
    )
  )
)

# -----------------------------
# 6) Server
# -----------------------------
server <- function(input, output, session) {
  app_data <- reactiveVal(initial_app_data)
  upload_status <- reactiveVal("Bundled demo data is active.")
  data_source_label <- reactiveVal("Bundled demo data")

  makeActiveBinding("cell_tbl", function(value) {
    if (missing(value)) app_data()$cell_tbl else stop("cell_tbl is read-only.")
  }, environment())
  makeActiveBinding("mat_list", function(value) {
    if (missing(value)) app_data()$mat_list else stop("mat_list is read-only.")
  }, environment())
  makeActiveBinding("gene_coords", function(value) {
    if (missing(value)) app_data()$gene_coords else stop("gene_coords is read-only.")
  }, environment())
  makeActiveBinding("gene_model_anno", function(value) {
    if (missing(value)) app_data()$gene_model_anno else stop("gene_model_anno is read-only.")
  }, environment())
  makeActiveBinding("peak_set", function(value) {
    if (missing(value)) app_data()$peak_set else stop("peak_set is read-only.")
  }, environment())
  makeActiveBinding("peak2gene_links", function(value) {
    if (missing(value)) app_data()$peak2gene_links else stop("peak2gene_links is read-only.")
  }, environment())
  makeActiveBinding("coaccessibility_links", function(value) {
    if (missing(value)) app_data()$coaccessibility_links else stop("coaccessibility_links is read-only.")
  }, environment())
  makeActiveBinding("track_info", function(value) {
    if (missing(value)) app_data()$track_info else stop("track_info is read-only.")
  }, environment())

  subset_open <- reactiveVal(FALSE)
  subset_open_cellinfo_1 <- reactiveVal(FALSE)
  subset_open_cellinfo_2 <- reactiveVal(FALSE)
  subset_open_coexpr <- reactiveVal(FALSE)
  subset_open_violin <- reactiveVal(FALSE)
  subset_open_prop <- reactiveVal(FALSE)
  subset_open_ridge <- reactiveVal(FALSE)
  subset_open_motif <- reactiveVal(FALSE)
  subset_open_volcano <- reactiveVal(FALSE)
  subset_open_track <- reactiveVal(FALSE)
  graphics_open_cellfeature <- reactiveVal(FALSE)
  graphics_open_cellinfo <- reactiveVal(FALSE)
  graphics_open_track <- reactiveVal(FALSE)
  cellinfo_palette_open <- reactiveVal(FALSE)
  cellinfo_palette_open_1 <- reactiveVal(FALSE)
  cellinfo_palette_open_2 <- reactiveVal(FALSE)
  applied_cellfeature_plot_height <- reactiveVal(520)
  applied_cellfeature_plot_width <- reactiveVal(620)
  applied_cellinfo_plot_height <- reactiveVal(520)
  applied_cellinfo_plot_width <- reactiveVal(620)
  applied_coexpr_plot_height <- reactiveVal(600)
  applied_coexpr_plot_width <- reactiveVal(800)
  applied_violin_plot_height <- reactiveVal(800)
  applied_violin_plot_width <- reactiveVal(1200)
  applied_prop_plot_height <- reactiveVal(800)
  applied_prop_plot_width <- reactiveVal(1200)
  applied_ridge_plot_height <- reactiveVal(800)
  applied_ridge_plot_width <- reactiveVal(1200)
  applied_volcano_plot_height <- reactiveVal(800)
  applied_volcano_plot_width <- reactiveVal(1200)
  applied_motif_plot_height <- reactiveVal(800)
  applied_motif_plot_width <- reactiveVal(1200)
  applied_track_plot_height <- reactiveVal(600)
  applied_track_plot_width <- reactiveVal(1400)
  violin_group_order_state <- reactiveVal(character(0))
  prop_x_order_state <- reactiveVal(character(0))
  prop_fill_order_state <- reactiveVal(character(0))
  motif_group_order_state <- reactiveVal(character(0))

  get_continuous_palette <- function(palette_name, n = 255) {
    palette_values <- archr_palettes[[palette_name]] %||% archr_palettes[["coolwarm"]]
    grDevices::colorRampPalette(unname(palette_values))(n)
  }

  track_levels <- reactive({
    unique(as.character(track_info$track))
  })

  track_colors <- reactive({
    levels <- track_levels()
    setNames(grDevices::hcl.colors(max(length(levels), 3), palette = "Dark 3")[seq_along(levels)], levels)
  })

  valid_gene_coords <- reactive({
    gene_coords[
      !is.na(gene_coords$symbol) &
        nzchar(as.character(gene_coords$symbol)) &
        !is.na(gene_coords$seqnames) &
        is.finite(gene_coords$start) &
        is.finite(gene_coords$end),
      ,
      drop = FALSE
    ]
  })

  gene_model_genes_df <- reactive({
    as.data.frame(gene_model_anno$genes)
  })

  gene_model_exons_df <- reactive({
    as.data.frame(gene_model_anno$exons)
  })

  compact_region <- function(chr, start, end) {
    list(
      chr = as.character(chr)[1],
      start = max(1L, as.integer(round(start))[1]),
      end = max(max(1L, as.integer(round(start))[1]) + 1L, as.integer(round(end))[1])
    )
  }

  get_gene_region <- function(symbol) {
    symbol <- as.character(symbol)[1]
    df <- valid_gene_coords()
    df <- df[as.character(df$symbol) == symbol, , drop = FALSE]
    validate(need(nrow(df) > 0, paste("Gene not found in gene annotation:", symbol)))

    chr <- as.character(df$seqnames)[1]
    df <- df[as.character(df$seqnames) == chr, , drop = FALSE]
    compact_region(chr, min(df$start, na.rm = TRUE), max(df$end, na.rm = TRUE))
  }

  make_region_gr <- function(chr, start, end) {
    GenomicRanges::GRanges(seqnames = chr, ranges = IRanges::IRanges(start = start, end = end))
  }

  summarise_bigwig_track <- function(bw_path, region, bins) {
    bw <- rtracklayer::BigWigFile(bw_path)
    region_gr <- make_region_gr(region$chr, region$start, region$end)
    summary_mat <- rtracklayer::summary(
      bw,
      which = region_gr,
      size = bins,
      type = "mean",
      as = "matrix"
    )

    values <- as.numeric(summary_mat[1, ])
    values[!is.finite(values)] <- 0
    data.frame(
      position = seq(region$start, region$end, length.out = length(values)),
      value = values
    )
  }

  assign_feature_lanes <- function(df, gap = 2500L) {
    if (nrow(df) == 0) {
      return(integer(0))
    }

    ord <- order(df$start, df$end)
    lane_end <- numeric(0)
    lane <- integer(nrow(df))

    for (idx in ord) {
      placed <- FALSE
      for (lane_idx in seq_along(lane_end)) {
        if (df$start[idx] > (lane_end[lane_idx] + gap)) {
          lane[idx] <- lane_idx
          lane_end[lane_idx] <- df$end[idx]
          placed <- TRUE
          break
        }
      }

      if (!placed) {
        lane_end <- c(lane_end, df$end[idx])
        lane[idx] <- length(lane_end)
      }
    }

    lane
  }

  resolve_peak2gene_link_object <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }

    if (methods::is(x, "GRanges") || is.data.frame(x) || methods::is(x, "DataFrame")) {
      return(x)
    }

    if (methods::is(x, "SimpleList") || is.list(x)) {
      x_list <- as.list(x)
      if ("Peak2GeneLinks" %in% names(x_list)) {
        return(x_list[["Peak2GeneLinks"]])
      }

      for (idx in seq_along(x_list)) {
        candidate <- x_list[[idx]]
        if (methods::is(candidate, "GRanges") || is.data.frame(candidate) || methods::is(candidate, "DataFrame")) {
          return(candidate)
        }
      }
    }

    NULL
  }

  resolve_coaccessibility_link_object <- function(x) {
    if (is.null(x)) {
      return(NULL)
    }

    if (methods::is(x, "GRanges") || is.data.frame(x) || methods::is(x, "DataFrame")) {
      return(x)
    }

    if (methods::is(x, "SimpleList") || is.list(x)) {
      x_list <- as.list(x)
      preferred_names <- c("CoAccessibility", "CoAccessibilityLinks", "coaccessibility_links")
      for (nm in preferred_names) {
        if (nm %in% names(x_list)) {
          return(x_list[[nm]])
        }
      }

      for (idx in seq_along(x_list)) {
        candidate <- x_list[[idx]]
        if (methods::is(candidate, "GRanges") || is.data.frame(candidate) || methods::is(candidate, "DataFrame")) {
          return(candidate)
        }
      }
    }

    NULL
  }

  extract_peak2gene_links <- function(region) {
    links_obj <- resolve_peak2gene_link_object(peak2gene_links)

    if (is.null(links_obj)) {
      return(data.frame())
    }

    if (methods::is(links_obj, "GRanges")) {
      df <- as.data.frame(links_obj)
      if (!all(c("seqnames", "start", "end") %in% names(df))) {
        return(data.frame())
      }

      value_col <- intersect(c("value", "correlation", "score"), names(df))
      df$value <- if (length(value_col) > 0) as.numeric(df[[value_col[1]]]) else 1

      tss_df <- as.data.frame(gene_model_anno$TSS)[, c("seqnames", "start"), drop = FALSE]
      tss_keys <- paste(as.character(tss_df$seqnames), tss_df$start, sep = ":")
      start_keys <- paste(as.character(df$seqnames), df$start, sep = ":")
      end_keys <- paste(as.character(df$seqnames), df$end, sep = ":")
      start_is_tss <- start_keys %in% tss_keys
      end_is_tss <- end_keys %in% tss_keys

      point_to_peak_midpoint <- function(chr_vec, pos_vec) {
        point_gr <- GenomicRanges::GRanges(
          seqnames = chr_vec,
          ranges = IRanges::IRanges(start = pos_vec, end = pos_vec)
        )
        mids <- as.numeric(pos_vec)
        hits <- GenomicRanges::findOverlaps(point_gr, peak_set, select = "first")
        has_hit <- !is.na(hits)
        if (any(has_hit)) {
          mids[has_hit] <- (GenomicRanges::start(peak_set)[hits[has_hit]] +
                            GenomicRanges::end(peak_set)[hits[has_hit]]) / 2
        }
        list(mid = mids, has_peak = has_hit)
      }

      start_peak <- point_to_peak_midpoint(df$seqnames, df$start)
      end_peak <- point_to_peak_midpoint(df$seqnames, df$end)

      gene_anchor <- ifelse(start_is_tss & !end_is_tss, df$start,
                            ifelse(end_is_tss & !start_is_tss, df$end,
                                   ifelse(start_is_tss & end_peak$has_peak, df$start,
                                          ifelse(end_is_tss & start_peak$has_peak, df$end, NA_real_))))
      peak_anchor <- ifelse(start_is_tss & !end_is_tss, end_peak$mid,
                            ifelse(end_is_tss & !start_is_tss, start_peak$mid,
                                   ifelse(start_is_tss & end_peak$has_peak, end_peak$mid,
                                          ifelse(end_is_tss & start_peak$has_peak, start_peak$mid, NA_real_))))

      df$peak_anchor <- peak_anchor
      df$gene_anchor <- gene_anchor

      keep <- as.character(df$seqnames) == region$chr &
        !is.na(df$peak_anchor) &
        !is.na(df$gene_anchor) &
        df$peak_anchor >= region$start &
        df$peak_anchor <= region$end &
        df$gene_anchor >= region$start &
        df$gene_anchor <= region$end
      df <- df[keep, c("peak_anchor", "gene_anchor", "value"), drop = FALSE]

      if (nrow(df) == 0) {
        return(data.frame())
      }

      df$x <- df$peak_anchor
      df$xend <- df$gene_anchor
      df$y <- 0.8
      df$yend <- 0.8
      return(df[, c("x", "xend", "y", "yend", "value"), drop = FALSE])
    }

    df <- as.data.frame(links_obj)
    nm <- colnames(df)
    required_sets <- list(
      c("peak_chr", "peak_start", "peak_end", "gene_chr", "gene_start", "gene_end"),
      c("seqnames", "start", "end", "gene_seqnames", "gene_start", "gene_end")
    )
    matched <- vapply(required_sets, function(cols) all(cols %in% nm), logical(1))
    if (!any(matched)) {
      return(data.frame())
    }

    cols <- required_sets[[which(matched)[1]]]
    names(df)[match(cols, names(df))] <- c("peak_chr", "peak_start", "peak_end", "gene_chr", "gene_start", "gene_end")
    value_col <- intersect(c("value", "correlation", "score"), names(df))
    df$value <- if (length(value_col) > 0) as.numeric(df[[value_col[1]]]) else 1

    keep <- as.character(df$peak_chr) == region$chr &
      as.character(df$gene_chr) == region$chr &
      df$peak_start >= region$start &
      df$peak_end <= region$end &
      df$gene_start >= region$start &
      df$gene_end <= region$end
    df <- df[keep, c("peak_start", "peak_end", "gene_start", "gene_end", "value"), drop = FALSE]

    if (nrow(df) == 0) {
      return(df)
    }

    df$x <- (df$peak_start + df$peak_end) / 2
    df$xend <- (df$gene_start + df$gene_end) / 2
    df$y <- 0.8
    df$yend <- 0.8
    df
  }

  extract_coaccessibility_links <- function(region) {
    links_obj <- resolve_coaccessibility_link_object(coaccessibility_links)

    if (is.null(links_obj)) {
      return(data.frame())
    }

    df <- as.data.frame(links_obj)
    nm <- colnames(df)

    if (methods::is(links_obj, "GRanges")) {
      if (!all(c("seqnames", "start", "end") %in% nm)) {
        return(data.frame())
      }

      value_col <- intersect(c("value", "correlation", "score"), nm)
      df$value <- if (length(value_col) > 0) as.numeric(df[[value_col[1]]]) else 1

      keep <- as.character(df$seqnames) == region$chr &
        df$start >= region$start &
        df$end <= region$end
      df <- df[keep, c("start", "end", "value"), drop = FALSE]
      if (nrow(df) == 0) {
        return(data.frame())
      }

      df$x <- df$start
      df$xend <- df$end
      df$y <- 0.8
      df$yend <- 0.8
      df$type <- "Co-accessibility"
      return(df[, c("x", "xend", "y", "yend", "value", "type"), drop = FALSE])
    }

    required_sets <- list(
      c("seqnames1", "start1", "end1", "seqnames2", "start2", "end2"),
      c("chr1", "start1", "end1", "chr2", "start2", "end2"),
      c("peak1_chr", "peak1_start", "peak1_end", "peak2_chr", "peak2_start", "peak2_end")
    )
    matched <- vapply(required_sets, function(cols) all(cols %in% nm), logical(1))
    if (!any(matched)) {
      return(data.frame())
    }

    cols <- required_sets[[which(matched)[1]]]
    names(df)[match(cols, names(df))] <- c("chr1", "start1", "end1", "chr2", "start2", "end2")
    value_col <- intersect(c("value", "correlation", "score"), names(df))
    df$value <- if (length(value_col) > 0) as.numeric(df[[value_col[1]]]) else 1

    keep <- as.character(df$chr1) == region$chr &
      as.character(df$chr2) == region$chr &
      df$start1 >= region$start &
      df$end1 <= region$end &
      df$start2 >= region$start &
      df$end2 <= region$end
    df <- df[keep, c("start1", "end1", "start2", "end2", "value"), drop = FALSE]

    if (nrow(df) == 0) {
      return(data.frame())
    }

    df$x <- (df$start1 + df$end1) / 2
    df$xend <- (df$start2 + df$end2) / 2
    df$y <- 0.8
    df$yend <- 0.8
    df$type <- "Co-accessibility"
    df[, c("x", "xend", "y", "yend", "value", "type"), drop = FALSE]
  }

  add_peak2gene_link_type <- function(df) {
    if (nrow(df) > 0) {
      df$type <- "Peak-to-gene"
    }
    df
  }

  build_peak2gene_curve_points <- function(df, region, baseline = 0.95, min_height = 0.18, max_height = 0.9, n_points = 80L) {
    if (nrow(df) == 0) {
      return(data.frame())
    }

    pieces <- lapply(seq_len(nrow(df)), function(idx) {
      x0 <- df$x[idx]
      x1 <- df$xend[idx]
      arc_height <- max_height
      t <- seq(0, 1, length.out = n_points)

      data.frame(
        group = paste(if ("type" %in% colnames(df)) df$type[idx] else "Peak-to-gene", idx, sep = "_"),
        x = x0 + (x1 - x0) * t,
        y = baseline - arc_height * sin(pi * t),
        value = df$value[idx],
        type = if ("type" %in% colnames(df)) df$type[idx] else "Peak-to-gene"
      )
    })

    do.call(rbind, pieces)
  }

  get_plot_font_sizes <- function(size_value = 18) {
    base_size <- if (is.character(size_value)) {
      switch(size_value, small = 14, large = 22, 18)
    } else {
      as.numeric(size_value %||% 18)
    }

    list(
      base = base_size,
      title = base_size + 2,
      axis = base_size + 4,
      text = max(9, base_size - 2),
      legend_title = base_size,
      legend_text = max(8, base_size - 3),
      strip = base_size
    )
  }

  add_group_labels <- function(plot_obj, dfp, x, y, label_col, show_labels, font_size = 18) {
    if (!isTRUE(show_labels) || is.null(label_col) || !(label_col %in% colnames(dfp)) || nrow(dfp) == 0) {
      return(plot_obj)
    }

    centers <- dfp %>%
      dplyr::filter(!is.na(.data[[label_col]]) & nzchar(as.character(.data[[label_col]]))) %>%
      dplyr::group_by(.data[[label_col]]) %>%
      dplyr::summarise(
        x = stats::median(.data[[x]], na.rm = TRUE),
        y = stats::median(.data[[y]], na.rm = TRUE),
        .groups = "drop"
      )

    colnames(centers)[1] <- "label"

    plot_obj +
      geom_text(
        data = centers,
        aes(x = x, y = y, label = label),
        inherit.aes = FALSE,
        size = max(3.2, as.numeric(font_size) / 3.2),
        fontface = "bold",
        family = "Arial",
        color = "black"
      )
  }

  get_track_scalebar <- function(region_width, target_frac = 0.12) {
    target <- max(1, region_width * target_frac)
    exponent <- floor(log10(target))
    base <- 10^exponent
    candidates <- c(1, 2, 5, 10) * base
    width <- candidates[which.min(abs(candidates - target))]

    label <- if (width >= 1e6) {
      paste0(format(width / 1e6, trim = TRUE, scientific = FALSE), " Mb")
    } else if (width >= 1e3) {
      paste0(format(width / 1e3, trim = TRUE, scientific = FALSE), " kb")
    } else {
      paste0(format(width, trim = TRUE, scientific = FALSE), " bp")
    }

    list(width = width, label = label)
  }

  meta_choices <- reactive({
    setdiff(colnames(cell_tbl), c("cell", "umap1", "umap2"))
  })

  output$active_data_source_ui <- renderUI({
    tagList(
      tags$div(class = "source-badge", data_source_label()),
      tags$p(
        class = "upload-help",
        paste0(
          "Cells: ", format(nrow(cell_tbl), big.mark = ","),
          " | GeneScore features: ", format(nrow(mat_list$GeneScore), big.mark = ","),
          " | Tracks: ", format(nrow(track_info), big.mark = ",")
        )
      )
    )
  })

  output$upload_status_ui <- renderUI({
    tags$p(class = "upload-help", upload_status())
  })

  continuous_meta_choices <- reactive({
    choices <- meta_choices()
    keep <- vapply(choices, function(col_name) {
      is.numeric(cell_tbl[[col_name]]) || is.integer(cell_tbl[[col_name]])
    }, logical(1))
    choices[keep]
  })

  discrete_meta_choices <- reactive({
    choices <- meta_choices()
    keep <- vapply(choices, function(col_name) {
      col_data <- cell_tbl[[col_name]]
      is.factor(col_data) || is.character(col_data) || is.logical(col_data)
    }, logical(1))
    choices[keep]
  })

  default_subset_col <- reactive({
    choices <- meta_choices()
    preferred <- c("Sample", "sample", "celltype", "cluster")
    hit <- preferred[preferred %in% choices]

    if (length(hit) > 0) {
      hit[1]
    } else {
      choices[1]
    }
  })

  subset_group_choices <- reactive({
    req(input$color_by)

    vals <- as.character(cell_tbl[[input$color_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  observe({
    choices <- meta_choices()
    discrete_choices <- discrete_meta_choices()
    continuous_choices <- continuous_meta_choices()
    req(length(choices) > 0)

    default_color <- if ("cluster" %in% choices) "cluster" else choices[1]
    updateSelectInput(session, "color_by", choices = choices, selected = default_color)
    updateSelectInput(session, "color_by_1", choices = choices, selected = default_color)
    updateSelectInput(session, "group_by_ridge", choices = choices, selected = default_color)
    updateSelectInput(session, "group_by_volcano", choices = choices, selected = default_color)
    updateSelectInput(session, "group_by_motif", choices = choices, selected = default_color)
    updateSelectInput(session, "highlight_by_cellinfo", choices = choices, selected = default_color)

    second_default <- if (length(choices) > 1) choices[2] else default_color
    if ("celltype" %in% choices) {
      second_default <- "celltype"
    }
    updateSelectInput(session, "color_by_2", choices = choices, selected = second_default)
    default_discrete <- if ("cluster" %in% discrete_choices) "cluster" else discrete_choices[1]
    second_discrete <- if ("celltype" %in% discrete_choices) "celltype" else if (length(discrete_choices) > 1) discrete_choices[2] else default_discrete
    default_continuous <- if ("TSSEnrichment" %in% continuous_choices) "TSSEnrichment" else continuous_choices[1]

    updateSelectInput(session, "violin_x_by", choices = discrete_choices, selected = default_discrete)
    updateSelectInput(session, "prop_x_by", choices = discrete_choices, selected = default_discrete)
    updateSelectInput(session, "prop_fill_by", choices = discrete_choices, selected = second_discrete)
    updateSelectInput(session, "violin_y_cellinfo", choices = continuous_choices, selected = default_continuous)
  })

  observe({
    req("Motif" %in% names(mat_list))
    motif_names <- rownames(mat_list[["Motif"]])
    req(!is.null(motif_names), length(motif_names) > 0)

    current_value <- isolate(input$motif_list) %||% ""
    if (!nzchar(trimws(current_value))) {
      default_motifs <- sample(motif_names, size = min(10, length(motif_names)))
      updateTextAreaInput(session, "motif_list", value = paste(default_motifs, collapse = ", "))
    }
  })

  observe({
    gene_choices <- sort(unique(as.character(valid_gene_coords()$symbol)))
    req(length(gene_choices) > 0)
    selected_gene <- isolate(input$track_gene)
    default_gene <- if (!is.null(selected_gene) && all(selected_gene %in% gene_choices)) {
      selected_gene
    } else if ("Xkr4" %in% gene_choices) {
      "Xkr4"
    } else {
      gene_choices[1]
    }
    updateSelectizeInput(session, "track_gene",
                         choices = gene_choices,
                         selected = default_gene,
                         server = TRUE)
  })

  observe({
    updateCheckboxGroupInput(session, "track_subset_values",
                             choices = as.character(track_info$track),
                             selected = as.character(track_info$track))
  })

  observeEvent(input$load_uploaded_data, {
    if (is.null(input$upload_sce) && is.null(input$upload_bigwig) && is.null(input$upload_track_support)) {
      upload_status("No uploaded files detected yet. Drag files into the upload boxes first.")
      showNotification("Upload at least one file before loading.", type = "warning")
      return()
    }

    tryCatch({
      sce_path <- input$upload_sce$datapath %||% NULL
      track_support_paths <- input$upload_track_support$datapath %||% character(0)
      bigwig_paths <- input$upload_bigwig$datapath %||% character(0)

      new_bundle <- build_bundle_from_uploads(
        base_bundle = app_data(),
        sce_path = sce_path,
        track_support_paths = track_support_paths,
        bigwig_paths = bigwig_paths
      )

      app_data(new_bundle)
      data_source_label("Uploaded dataset")
      upload_status(
        paste0(
          "Loaded uploaded data successfully. Cells: ", format(nrow(new_bundle$cell_tbl), big.mark = ","),
          ", GeneScore features: ", format(nrow(new_bundle$mat_list$GeneScore), big.mark = ","),
          ", Tracks: ", format(nrow(new_bundle$track_info), big.mark = ",")
        )
      )
      showNotification("Uploaded data loaded successfully.", type = "message")
    }, error = function(e) {
      upload_status(paste("Upload failed:", conditionMessage(e)))
      showNotification(conditionMessage(e), type = "error", duration = NULL)
    })
  })

  observeEvent(input$reset_demo_data, {
    app_data(initial_app_data)
    data_source_label("Bundled demo data")
    upload_status("Bundled demo data is active.")
    showNotification("Reset to the bundled demo dataset.", type = "message")
  })

  observeEvent(input$matrix_type_motif, {
    req(input$matrix_type_motif)
    feature_names <- rownames(mat_list[[input$matrix_type_motif]])
    req(!is.null(feature_names), length(feature_names) > 0)

    default_features <- sample(feature_names, size = min(10, length(feature_names)))
    updateSelectizeInput(session, "motif_feature_select",
                         choices = feature_names,
                         selected = default_features[1],
                         server = TRUE)
    updateTextAreaInput(session, "motif_list", value = paste(default_features, collapse = ", "))
  }, ignoreInit = FALSE)

  observeEvent(input$add_motif_feature, {
    req(input$motif_feature_select)

    current_features <- parse_motif_list(input$motif_list)
    updated_features <- unique(c(current_features, as.character(input$motif_feature_select)))
    updated_features <- updated_features[seq_len(min(50, length(updated_features)))]

    updateTextAreaInput(session, "motif_list", value = paste(updated_features, collapse = ", "))
  }, ignoreInit = TRUE)

  observe({
    feature_names <- rownames(mat_list[["Motif"]])
    req(!is.null(feature_names), length(feature_names) > 0)

    updateSelectizeInput(session, "ridge_motif_select",
                         choices = feature_names,
                         selected = character(0),
                         server = TRUE)

    if (!nzchar(trimws(input$ridge_list %||% ""))) {
      updateTextAreaInput(session, "ridge_list",
                          value = paste(feature_names[seq_len(min(6, length(feature_names)))], collapse = ", "))
    }
  })

  observeEvent(input$add_ridge_motif, {
    req(input$ridge_motif_select)

    current_features <- parse_motif_list(input$ridge_list)
    updated_features <- unique(c(current_features, as.character(input$ridge_motif_select)))
    updated_features <- updated_features[seq_len(min(12, length(updated_features)))]

    updateTextAreaInput(session, "ridge_list", value = paste(updated_features, collapse = ", "))
    updateSelectizeInput(session, "ridge_motif_select", selected = character(0), server = TRUE)
  })

  observe({
    req(input$group_by_volcano)
    dfp <- filtered_cell_tbl_volcano()
    group_choices <- as.character(dfp[[input$group_by_volcano]])
    group_choices <- natural_sort_values(group_choices)
    req(length(group_choices) > 0)

    selected_1 <- if (!is.null(input$volcano_group_1) && input$volcano_group_1 %in% group_choices) {
      input$volcano_group_1
    } else {
      group_choices[1]
    }
    group_2_choices <- c("All others", setdiff(group_choices, selected_1))
    selected_2 <- if (!is.null(input$volcano_group_2) && input$volcano_group_2 %in% group_2_choices) {
      input$volcano_group_2
    } else {
      "All others"
    }

    updateSelectInput(session, "volcano_group_1", choices = group_choices, selected = selected_1)
    updateSelectInput(session, "volcano_group_2", choices = group_2_choices, selected = selected_2)
  })

  observeEvent(input$toggle_subset, {
    subset_open(!subset_open())
  })

  observeEvent(input$toggle_subset_cellinfo_1, {
    subset_open_cellinfo_1(!subset_open_cellinfo_1())
  })

  observeEvent(input$toggle_subset_cellinfo_2, {
    subset_open_cellinfo_2(!subset_open_cellinfo_2())
  })

  observeEvent(input$toggle_subset_coexpr, {
    subset_open_coexpr(!subset_open_coexpr())
  })

  observeEvent(input$toggle_subset_violin, {
    subset_open_violin(!subset_open_violin())
  })

  observeEvent(input$toggle_subset_prop, {
    subset_open_prop(!subset_open_prop())
  })

  observeEvent(input$toggle_subset_ridge, {
    subset_open_ridge(!subset_open_ridge())
  })

  observeEvent(input$toggle_subset_motif, {
    subset_open_motif(!subset_open_motif())
  })

  observeEvent(input$toggle_subset_volcano, {
    subset_open_volcano(!subset_open_volcano())
  })

  observeEvent(input$toggle_graphics_cellfeature, {
    graphics_open_cellfeature(!graphics_open_cellfeature())
  })

  observeEvent(input$toggle_graphics_cellinfo, {
    graphics_open_cellinfo(!graphics_open_cellinfo())
  })

  observeEvent(input$toggle_cellinfo_palette, {
    cellinfo_palette_open(!cellinfo_palette_open())
  })

  observeEvent(input$toggle_cellinfo_palette_1, {
    cellinfo_palette_open_1(!cellinfo_palette_open_1())
  })

  observeEvent(input$toggle_cellinfo_palette_2, {
    cellinfo_palette_open_2(!cellinfo_palette_open_2())
  })

  observeEvent(input$toggle_subset_track, {
    subset_open_track(!subset_open_track())
  })

  observeEvent(input$toggle_graphics_track, {
    graphics_open_track(!graphics_open_track())
  })

  observeEvent(input$update_cellfeature_view, {
    applied_cellfeature_plot_height(input$cellfeature_plot_height_input %||% 520)
    applied_cellfeature_plot_width(input$cellfeature_plot_width_input %||% 620)
  }, ignoreInit = TRUE)

  observeEvent(input$update_cellinfo_view, {
    applied_cellinfo_plot_height(input$cellinfo_plot_height_input %||% 520)
    applied_cellinfo_plot_width(input$cellinfo_plot_width_input %||% 620)
  }, ignoreInit = TRUE)

  observeEvent(input$update_coexpr_view, {
    applied_coexpr_plot_height(input$coexpr_plot_height_input %||% 600)
    applied_coexpr_plot_width(input$coexpr_plot_width_input %||% 800)
  }, ignoreInit = TRUE)

  observeEvent(input$update_violin_view, {
    applied_violin_plot_height(input$violin_plot_height_input %||% 800)
    applied_violin_plot_width(input$violin_plot_width_input %||% 1200)
  }, ignoreInit = TRUE)

  observeEvent(input$update_prop_view, {
    applied_prop_plot_height(input$prop_plot_height_input %||% 800)
    applied_prop_plot_width(input$prop_plot_width_input %||% 1200)
  }, ignoreInit = TRUE)

  observeEvent(input$update_ridge_view, {
    applied_ridge_plot_height(input$ridge_plot_height_input %||% 800)
    applied_ridge_plot_width(input$ridge_plot_width_input %||% 1200)
  }, ignoreInit = TRUE)

  observeEvent(input$update_volcano_view, {
    applied_volcano_plot_height(input$volcano_plot_height_input %||% 800)
    applied_volcano_plot_width(input$volcano_plot_width_input %||% 1200)
  }, ignoreInit = TRUE)

  observeEvent(input$update_motif_view, {
    applied_motif_plot_height(input$motif_plot_height_input %||% 800)
    applied_motif_plot_width(input$motif_plot_width_input %||% 1200)
  }, ignoreInit = TRUE)

  observeEvent(input$update_track_view, {
    applied_track_plot_height(input$track_plot_height_input %||% 600)
    applied_track_plot_width(input$track_plot_width_input %||% 1400)
  }, ignoreInit = TRUE)

  output$subset_controls <- renderUI({
    if (!subset_open()) {
      return(NULL)
    }

    selected_col <- input$color_by
    req(!is.null(selected_col), selected_col %in% meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    tagList(
      checkboxGroupInput("subset_values", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups", "Select all groups"),
        actionButton("deselect_all_groups", "Deselect all groups")
      )
    )
  })

  output$subset_controls_cellinfo_1 <- renderUI({
    if (!subset_open_cellinfo_1()) {
      return(NULL)
    }

    selected_col <- input$color_by_1
    req(!is.null(selected_col), selected_col %in% meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_cellinfo_1)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    div(
      class = "subset-panel-compact subset-panel-large cellinfo-side-panel",
      checkboxGroupInput("subset_values_cellinfo_1", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_cellinfo_1", "Select all groups"),
        actionButton("deselect_all_groups_cellinfo_1", "Deselect all groups")
      )
    )
  })

  output$subset_controls_cellinfo_2 <- renderUI({
    if (!subset_open_cellinfo_2()) {
      return(NULL)
    }

    selected_col <- input$color_by_2
    req(!is.null(selected_col), selected_col %in% meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_cellinfo_2)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    div(
      class = "subset-panel-compact subset-panel-large cellinfo-side-panel",
      checkboxGroupInput("subset_values_cellinfo_2", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_cellinfo_2", "Select all groups"),
        actionButton("deselect_all_groups_cellinfo_2", "Deselect all groups")
      )
    )
  })

  output$subset_controls_coexpr <- renderUI({
    if (!subset_open_coexpr()) {
      return(NULL)
    }

    choices <- meta_choices()
    req(length(choices) > 0)

    selected_col <- input$subset_by_coexpr
    if (is.null(selected_col) || !(selected_col %in% choices)) {
      selected_col <- default_subset_col()
    }

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_coexpr)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    div(
      class = "subset-panel-compact subset-panel-large cellinfo-side-panel",
      h4("Cell information to subset:", class = "subset-panel-title"),
      selectInput("subset_by_coexpr", NULL, choices = choices, selected = selected_col),
      checkboxGroupInput("subset_values_coexpr", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_coexpr", "Select all groups"),
        actionButton("deselect_all_groups_coexpr", "Deselect all groups")
      )
    )
  })

  output$subset_controls_violin <- renderUI({
    if (!subset_open_violin()) {
      return(NULL)
    }

    selected_col <- input$violin_x_by
    req(!is.null(selected_col), selected_col %in% discrete_meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_violin)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    tagList(
      checkboxGroupInput("subset_values_violin", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_violin", "Select all groups"),
        actionButton("deselect_all_groups_violin", "Deselect all groups")
      )
    )
  })

  output$subset_controls_prop <- renderUI({
    if (!subset_open_prop()) {
      return(NULL)
    }

    selected_col <- input$prop_x_by
    req(!is.null(selected_col), selected_col %in% discrete_meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_prop)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    tagList(
      checkboxGroupInput("subset_values_prop", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_prop", "Select all groups"),
        actionButton("deselect_all_groups_prop", "Deselect all groups")
      )
    )
  })

  output$subset_controls_motif <- renderUI({
    if (!subset_open_motif()) {
      return(NULL)
    }

    selected_col <- input$group_by_motif
    req(!is.null(selected_col), selected_col %in% meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_motif)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    tagList(
      checkboxGroupInput("subset_values_motif", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_motif", "Select all groups"),
        actionButton("deselect_all_groups_motif", "Deselect all groups")
      )
    )
  })

  output$subset_controls_ridge <- renderUI({
    if (!subset_open_ridge()) {
      return(NULL)
    }

    selected_col <- input$group_by_ridge
    req(!is.null(selected_col), selected_col %in% meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_ridge)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    tagList(
      checkboxGroupInput("subset_values_ridge", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_ridge", "Select all groups"),
        actionButton("deselect_all_groups_ridge", "Deselect all groups")
      )
    )
  })

  output$subset_controls_volcano <- renderUI({
    if (!subset_open_volcano()) {
      return(NULL)
    }

    selected_col <- input$group_by_volcano
    req(!is.null(selected_col), selected_col %in% meta_choices())

    group_choices <- natural_sort_values(cell_tbl[[selected_col]])

    selected_groups <- isolate(input$subset_values_volcano)
    if (is.null(selected_groups) || !all(selected_groups %in% group_choices)) {
      selected_groups <- group_choices
    }

    tagList(
      checkboxGroupInput("subset_values_volcano", NULL,
                         choices = group_choices,
                         selected = selected_groups),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_groups_volcano", "Select all groups"),
        actionButton("deselect_all_groups_volcano", "Deselect all groups")
      )
    )
  })

  output$subset_controls_track <- renderUI({
    if (!subset_open_track()) {
      return(NULL)
    }

    all_tracks <- as.character(track_info$track)
    selected_tracks <- isolate(input$track_subset_values)
    if (is.null(selected_tracks) || !all(selected_tracks %in% all_tracks)) {
      selected_tracks <- all_tracks
    }

    tagList(
      checkboxGroupInput("track_subset_values", NULL,
                         choices = all_tracks,
                         selected = selected_tracks),
      div(
        class = "checkbox-group-buttons",
        actionButton("select_all_tracks", "Select all groups"),
        actionButton("deselect_all_tracks", "Deselect all groups")
      )
    )
  })

  output$graphics_controls_cellfeature <- renderUI({
    if (!graphics_open_cellfeature()) {
      return(NULL)
    }

    tagList(
      fluidRow(
        column(6, checkboxInput("cellfeature_label_clusters", "Show labels on the plot", FALSE)),
        column(6, sliderInput("cellfeature_font_size", "Font size", min = 10, max = 32, value = 18, step = 1))
      ),
      fluidRow(
        column(6, sliderInput("pt_size", "Point size", min = 0.2, max = 2.5, value = 0.6, step = 0.1)),
        column(6, sliderInput("cellfeature_legend_text_size", "Legend text size", min = 8, max = 28, value = 15, step = 1))
      )
    )
  })

  build_group_color_picker_controls <- function(palette_input_id, palette_value, groups, color_prefix) {
    palette_choices <- c("color1" = "Original",
                         "color2" = "White-Red",
                         "color3" = "Blue-Yellow-Red",
                         "color4" = "Yellow-Green-Purple")

    groups <- groups[!is.na(groups) & nzchar(groups)]
    groups <- natural_sort_values(groups)
    state_id <- paste0(color_prefix, "_state")
    group_id <- paste0(color_prefix, "_group")
    picker_id <- paste0(color_prefix, "_picker")
    text_id <- paste0(color_prefix, "_text")
    current_state <- input[[state_id]]
    current_colors <- parse_custom_group_colors(current_state, groups)
    selected_group <- isolate(input[[group_id]])
    if (is.null(selected_group) || !(selected_group %in% groups)) {
      selected_group <- groups[1] %||% ""
    }

    default_colors <- make_palette_discrete_colors(groups, palette_value)
    color_value <- if (nzchar(selected_group) && selected_group %in% names(current_colors)) {
      current_colors[[selected_group]]
    } else if (nzchar(selected_group)) {
      default_colors[[selected_group]]
    } else {
      "#1F77B4"
    }

    tagList(
      selectInput(palette_input_id, NULL,
                  choices = palette_choices,
                  selected = palette_value %||% "Original"),
      tags$p("Advanced colors: choose a group, then set its color.", style = "margin-bottom:8px;"),
      selectInput(group_id, "Group:",
                  choices = groups,
                  selected = selected_group),
      div(
        style = "display:flex; align-items:center; gap:10px; margin-bottom:8px; flex-wrap:wrap;",
        tags$input(
          id = picker_id,
          type = "color",
          value = color_value,
          oninput = sprintf(
            "var hex = this.value.toUpperCase(); Shiny.setInputValue('%s', hex, {priority: 'event'}); var el = document.getElementById('%s'); if (el) { el.value = hex; el.dispatchEvent(new Event('input', {bubbles: true})); el.dispatchEvent(new Event('change', {bubbles: true})); }",
            picker_id, text_id
          ),
          style = "width:52px; height:36px; padding:0; border:none; background:none;"
        ),
        textInput(text_id, "Hex color:", value = color_value, placeholder = "#1F77B4", width = "140px")
      ),
      tags$div(
        style = "display:none;",
        textAreaInput(state_id, "Stored colors", value = current_state %||% "", rows = 2)
      )
    )
  }

  parse_custom_group_colors <- function(text_value, allowed_groups) {
    if (is.null(text_value) || !nzchar(trimws(text_value))) {
      return(setNames(character(0), character(0)))
    }

    lines <- unlist(strsplit(text_value, "[\n;]+"))
    lines <- trimws(lines)
    lines <- lines[nzchar(lines)]
    if (length(lines) == 0) {
      return(setNames(character(0), character(0)))
    }

    parsed <- lapply(lines, function(line) {
      parts <- strsplit(line, "=", fixed = TRUE)[[1]]
      if (length(parts) != 2) {
        return(NULL)
      }

      group_name <- trimws(parts[1])
      hex_code <- toupper(trimws(parts[2]))
      if (!nzchar(group_name) || !(group_name %in% allowed_groups) || !grepl("^#[A-Fa-f0-9]{6}$", hex_code)) {
        return(NULL)
      }

      stats::setNames(hex_code, group_name)
    })

    parsed <- Filter(Negate(is.null), parsed)
    if (length(parsed) == 0) {
      return(setNames(character(0), character(0)))
    }

    custom_colors <- unlist(parsed, use.names = TRUE)
    custom_colors[!duplicated(names(custom_colors), fromLast = TRUE)]
  }

  build_custom_group_color_state <- function(custom_colors) {
    if (is.null(custom_colors) || length(custom_colors) == 0) {
      return("")
    }
    paste(paste(names(custom_colors), unname(custom_colors), sep = "="), collapse = "\n")
  }

  upsert_custom_group_color_state <- function(state_value, allowed_groups, group_name, color_value) {
    custom_colors <- parse_custom_group_colors(state_value, allowed_groups)
    if (is.null(group_name) || !nzchar(group_name) || !(group_name %in% allowed_groups) ||
        is.null(color_value) || !grepl("^#[A-Fa-f0-9]{6}$", color_value)) {
      return(build_custom_group_color_state(custom_colors))
    }
    custom_colors[[group_name]] <- toupper(color_value)
    build_custom_group_color_state(custom_colors)
  }

  natural_sort_values <- function(values) {
    values <- unique(as.character(values))
    values <- values[!is.na(values) & nzchar(values)]
    if (length(values) <= 1) {
      return(values)
    }

    matches <- regexec("^([^0-9]*?)([0-9]+)$", values, perl = TRUE)
    parts <- regmatches(values, matches)
    if (!all(lengths(parts) == 3L)) {
      return(values)
    }

    prefixes <- vapply(parts, `[`, character(1), 2)
    numbers <- suppressWarnings(as.numeric(vapply(parts, `[`, character(1), 3)))
    values[order(tolower(prefixes), numbers, tolower(values))]
  }

  get_discrete_levels <- function(column_name, present_values = NULL) {
    values <- if (is.factor(cell_tbl[[column_name]])) {
      levels(cell_tbl[[column_name]])
    } else {
      unique(as.character(cell_tbl[[column_name]]))
    }

    values <- natural_sort_values(values)
    if (!is.null(present_values)) {
      present_values <- unique(as.character(present_values))
      present_values <- present_values[!is.na(present_values) & nzchar(present_values)]
      values <- values[values %in% present_values]
    }

    values
  }

  apply_custom_order <- function(default_levels, custom_levels) {
    if (is.null(custom_levels) || length(custom_levels) == 0) {
      return(default_levels)
    }

    custom_levels <- unique(as.character(custom_levels))
    custom_levels <- custom_levels[custom_levels %in% default_levels]
    c(custom_levels, setdiff(default_levels, custom_levels))
  }

  move_group_order_item <- function(order_values, selected_value, direction = c("up", "down", "top", "bottom")) {
    direction <- match.arg(direction)
    order_values <- unique(as.character(order_values))
    if (is.null(selected_value) || !nzchar(selected_value) || !(selected_value %in% order_values)) {
      return(order_values)
    }

    idx <- match(selected_value, order_values)
    if (direction == "up" && idx > 1) {
      order_values[c(idx - 1, idx)] <- order_values[c(idx, idx - 1)]
    } else if (direction == "down" && idx < length(order_values)) {
      order_values[c(idx, idx + 1)] <- order_values[c(idx + 1, idx)]
    } else if (direction == "top" && idx > 1) {
      order_values <- c(selected_value, order_values[-idx])
    } else if (direction == "bottom" && idx < length(order_values)) {
      order_values <- c(order_values[-idx], selected_value)
    }

    order_values
  }

  build_group_order_ui <- function(base_id, label, values, selected_value = NULL,
                                   help_text = "Choose a group, then use the buttons to change plot order.") {
    values <- unique(as.character(values))
    values <- values[!is.na(values) & nzchar(values)]
    if (length(values) == 0) {
      return(NULL)
    }

    if (is.null(selected_value) || !(selected_value %in% values)) {
      selected_value <- values[1]
    }

    tags$div(
      class = "group-order-panel",
      tags$label(class = "control-label", label),
      tags$div(class = "group-order-helper", help_text),
      selectInput(
        paste0(base_id, "_select"),
        NULL,
        choices = values,
        selected = selected_value
      ),
      div(
        class = "group-order-buttons",
        actionButton(paste0(base_id, "_top"), "Top"),
        actionButton(paste0(base_id, "_up"), "Up"),
        actionButton(paste0(base_id, "_down"), "Down"),
        actionButton(paste0(base_id, "_bottom"), "Bottom"),
        actionButton(paste0(base_id, "_reset"), "Reset")
      )
    )
  }

  output$cellinfo_palette_controls <- renderUI({
    if (!cellinfo_palette_open()) {
      return(NULL)
    }

    req(input$color_by)
    groups <- as.character(filtered_cell_tbl()[[input$color_by]])
    build_group_color_picker_controls("cellinfo_palette", input$cellinfo_palette, groups, "cellinfo_palette_custom")
  })

  output$cellinfo_palette_controls_1 <- renderUI({
    if (!cellinfo_palette_open_1()) {
      return(NULL)
    }

    req(input$color_by_1)
    groups <- as.character(filtered_cell_tbl_cellinfo_1()[[input$color_by_1]])
    div(
      class = "subset-panel-compact subset-panel-large inline-toggle-panel cellinfo-side-panel",
      build_group_color_picker_controls("cellinfo_pair_palette_1", input$cellinfo_pair_palette_1, groups, "cellinfo_pair_palette_custom_1")
    )
  })

  output$cellinfo_palette_controls_2 <- renderUI({
    if (!cellinfo_palette_open_2()) {
      return(NULL)
    }

    req(input$color_by_2)
    groups <- as.character(filtered_cell_tbl_cellinfo_2()[[input$color_by_2]])
    div(
      class = "subset-panel-compact subset-panel-large inline-toggle-panel cellinfo-side-panel",
      build_group_color_picker_controls("cellinfo_pair_palette_2", input$cellinfo_pair_palette_2, groups, "cellinfo_pair_palette_custom_2")
    )
  })

  observe({
    req(input$color_by)
    allowed_groups <- natural_sort_values(filtered_cell_tbl()[[input$color_by]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    req(length(allowed_groups) > 0)

    selected_group <- input$cellinfo_palette_custom_group %||% allowed_groups[1]
    if (!(selected_group %in% allowed_groups)) {
      selected_group <- allowed_groups[1]
    }

    current_colors <- parse_custom_group_colors(input$cellinfo_palette_custom_state, allowed_groups)
    default_colors <- make_palette_discrete_colors(allowed_groups, input$cellinfo_palette)
    selected_color <- if (selected_group %in% names(current_colors)) {
      current_colors[[selected_group]]
    } else {
      default_colors[[selected_group]]
    }

    updateSelectInput(session, "cellinfo_palette_custom_group",
                      choices = allowed_groups,
                      selected = selected_group)
    updateTextInput(session, "cellinfo_palette_custom_text", value = selected_color)
  })

  observeEvent(input$cellinfo_palette_custom_picker, {
    req(input$color_by, input$cellinfo_palette_custom_group)
    allowed_groups <- natural_sort_values(filtered_cell_tbl()[[input$color_by]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    state_value <- upsert_custom_group_color_state(input$cellinfo_palette_custom_state, allowed_groups,
                                                   input$cellinfo_palette_custom_group, input$cellinfo_palette_custom_picker)
    updateTextAreaInput(session, "cellinfo_palette_custom_state", value = state_value)
    updateTextInput(session, "cellinfo_palette_custom_text", value = toupper(input$cellinfo_palette_custom_picker))
  }, ignoreInit = TRUE)

  observeEvent(input$cellinfo_palette_custom_text, {
    req(input$color_by, input$cellinfo_palette_custom_group)
    if (!grepl("^#[A-Fa-f0-9]{6}$", input$cellinfo_palette_custom_text %||% "")) {
      return()
    }
    allowed_groups <- natural_sort_values(filtered_cell_tbl()[[input$color_by]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    state_value <- upsert_custom_group_color_state(input$cellinfo_palette_custom_state, allowed_groups,
                                                   input$cellinfo_palette_custom_group, input$cellinfo_palette_custom_text)
    updateTextAreaInput(session, "cellinfo_palette_custom_state", value = state_value)
  }, ignoreInit = TRUE)

  observe({
    req(input$color_by_1)
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_1()[[input$color_by_1]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    req(length(allowed_groups) > 0)

    selected_group <- input$cellinfo_pair_palette_custom_1_group %||% allowed_groups[1]
    if (!(selected_group %in% allowed_groups)) {
      selected_group <- allowed_groups[1]
    }

    current_colors <- parse_custom_group_colors(input$cellinfo_pair_palette_custom_1_state, allowed_groups)
    default_colors <- make_palette_discrete_colors(allowed_groups, input$cellinfo_pair_palette_1)
    selected_color <- if (selected_group %in% names(current_colors)) {
      current_colors[[selected_group]]
    } else {
      default_colors[[selected_group]]
    }

    updateSelectInput(session, "cellinfo_pair_palette_custom_1_group",
                      choices = allowed_groups,
                      selected = selected_group)
    updateTextInput(session, "cellinfo_pair_palette_custom_1_text", value = selected_color)
  })

  observeEvent(input$cellinfo_pair_palette_custom_1_picker, {
    req(input$color_by_1, input$cellinfo_pair_palette_custom_1_group)
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_1()[[input$color_by_1]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    state_value <- upsert_custom_group_color_state(input$cellinfo_pair_palette_custom_1_state, allowed_groups,
                                                   input$cellinfo_pair_palette_custom_1_group, input$cellinfo_pair_palette_custom_1_picker)
    updateTextAreaInput(session, "cellinfo_pair_palette_custom_1_state", value = state_value)
    updateTextInput(session, "cellinfo_pair_palette_custom_1_text", value = toupper(input$cellinfo_pair_palette_custom_1_picker))
  }, ignoreInit = TRUE)

  observeEvent(input$cellinfo_pair_palette_custom_1_text, {
    req(input$color_by_1, input$cellinfo_pair_palette_custom_1_group)
    if (!grepl("^#[A-Fa-f0-9]{6}$", input$cellinfo_pair_palette_custom_1_text %||% "")) {
      return()
    }
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_1()[[input$color_by_1]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    state_value <- upsert_custom_group_color_state(input$cellinfo_pair_palette_custom_1_state, allowed_groups,
                                                   input$cellinfo_pair_palette_custom_1_group, input$cellinfo_pair_palette_custom_1_text)
    updateTextAreaInput(session, "cellinfo_pair_palette_custom_1_state", value = state_value)
  }, ignoreInit = TRUE)

  observe({
    req(input$color_by_2)
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_2()[[input$color_by_2]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    req(length(allowed_groups) > 0)

    selected_group <- input$cellinfo_pair_palette_custom_2_group %||% allowed_groups[1]
    if (!(selected_group %in% allowed_groups)) {
      selected_group <- allowed_groups[1]
    }

    current_colors <- parse_custom_group_colors(input$cellinfo_pair_palette_custom_2_state, allowed_groups)
    default_colors <- make_palette_discrete_colors(allowed_groups, input$cellinfo_pair_palette_2)
    selected_color <- if (selected_group %in% names(current_colors)) {
      current_colors[[selected_group]]
    } else {
      default_colors[[selected_group]]
    }

    updateSelectInput(session, "cellinfo_pair_palette_custom_2_group",
                      choices = allowed_groups,
                      selected = selected_group)
    updateTextInput(session, "cellinfo_pair_palette_custom_2_text", value = selected_color)
  })

  observeEvent(input$cellinfo_pair_palette_custom_2_picker, {
    req(input$color_by_2, input$cellinfo_pair_palette_custom_2_group)
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_2()[[input$color_by_2]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    state_value <- upsert_custom_group_color_state(input$cellinfo_pair_palette_custom_2_state, allowed_groups,
                                                   input$cellinfo_pair_palette_custom_2_group, input$cellinfo_pair_palette_custom_2_picker)
    updateTextAreaInput(session, "cellinfo_pair_palette_custom_2_state", value = state_value)
    updateTextInput(session, "cellinfo_pair_palette_custom_2_text", value = toupper(input$cellinfo_pair_palette_custom_2_picker))
  }, ignoreInit = TRUE)

  observeEvent(input$cellinfo_pair_palette_custom_2_text, {
    req(input$color_by_2, input$cellinfo_pair_palette_custom_2_group)
    if (!grepl("^#[A-Fa-f0-9]{6}$", input$cellinfo_pair_palette_custom_2_text %||% "")) {
      return()
    }
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_2()[[input$color_by_2]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    state_value <- upsert_custom_group_color_state(input$cellinfo_pair_palette_custom_2_state, allowed_groups,
                                                   input$cellinfo_pair_palette_custom_2_group, input$cellinfo_pair_palette_custom_2_text)
    updateTextAreaInput(session, "cellinfo_pair_palette_custom_2_state", value = state_value)
  }, ignoreInit = TRUE)

  output$graphics_controls_cellinfo <- renderUI({
    if (!graphics_open_cellinfo()) {
      return(NULL)
    }

    tagList(
      fluidRow(
        column(12, checkboxInput("cellinfo_label_clusters", "Show labels on the plot", FALSE))
      ),
      fluidRow(
        column(6, sliderInput("cellinfo_font_size", "Font size", min = 10, max = 32, value = 18, step = 1)),
        column(6, sliderInput("cellinfo_legend_text_size", "Legend text size", min = 8, max = 28, value = 15, step = 1))
      ),
      fluidRow(
        column(6, sliderInput("pt_size_cellinfo", "Point size", min = 0.2, max = 2.5, value = 0.6, step = 0.1))
      )
    )
  })

  output$highlight_groups_cellinfo <- renderUI({
    req(input$highlight_by_cellinfo)
    group_choices <- as.character(cell_tbl[[input$highlight_by_cellinfo]])
    group_choices <- natural_sort_values(group_choices)

    selected_groups <- isolate(input$highlight_values_cellinfo)
    if (is.null(selected_groups)) {
      selected_groups <- character(0)
    } else {
      selected_groups <- intersect(selected_groups, group_choices)
    }

    selectizeInput(
      "highlight_values_cellinfo", "Groups to highlight:",
      choices = group_choices,
      selected = selected_groups,
      multiple = TRUE,
      options = list(maxOptions = 2000, plugins = list("remove_button"))
    )
  })

  output$graphics_controls_track <- renderUI({
    if (!graphics_open_track()) {
      return(NULL)
    }

    div(
      class = "sidebar-compact controls-top",
      fluidRow(
        column(
          width = 5,
          checkboxInput("track_show_gene_panel", "Display gene panel", TRUE),
          checkboxInput("track_show_peak_panel", "Display peak panel", FALSE),
          checkboxInput("track_show_link_panel", "Display links panel", FALSE),
          checkboxInput("track_show_axis", "Show axis", TRUE)
        ),
        column(
          width = 7,
          sliderInput("track_name_text_size", "Track label size",
                      min = 10, max = 28, value = 18, step = 1),
          sliderInput("track_gene_text_size", "Gene label size",
                      min = 10, max = 28, value = 18, step = 1),
          sliderInput("track_signal_height", "Signal track height",
                      min = 20, max = 60, value = 34, step = 2),
          sliderInput("track_panel_title_size", "Panel title size",
                      min = 10, max = 28, value = 18, step = 1)
        )
      )
    )
  })

  observeEvent(input$select_all_groups, {
    req(subset_open(), input$color_by)
    updateCheckboxGroupInput(session, "subset_values", selected = subset_group_choices())
  })

  observeEvent(input$deselect_all_groups, {
    req(subset_open(), input$color_by)
    updateCheckboxGroupInput(session, "subset_values", selected = character(0))
  })

  subset_group_choices_cellinfo_1 <- reactive({
    req(input$color_by_1)

    vals <- as.character(cell_tbl[[input$color_by_1]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  subset_group_choices_cellinfo_2 <- reactive({
    req(input$color_by_2)

    vals <- as.character(cell_tbl[[input$color_by_2]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  observeEvent(input$select_all_groups_cellinfo_1, {
    req(subset_open_cellinfo_1(), input$color_by_1)
    updateCheckboxGroupInput(session, "subset_values_cellinfo_1", selected = subset_group_choices_cellinfo_1())
  })

  observeEvent(input$deselect_all_groups_cellinfo_1, {
    req(subset_open_cellinfo_1(), input$color_by_1)
    updateCheckboxGroupInput(session, "subset_values_cellinfo_1", selected = character(0))
  })

  observeEvent(input$select_all_groups_cellinfo_2, {
    req(subset_open_cellinfo_2(), input$color_by_2)
    updateCheckboxGroupInput(session, "subset_values_cellinfo_2", selected = subset_group_choices_cellinfo_2())
  })

  observeEvent(input$deselect_all_groups_cellinfo_2, {
    req(subset_open_cellinfo_2(), input$color_by_2)
    updateCheckboxGroupInput(session, "subset_values_cellinfo_2", selected = character(0))
  })

  subset_group_choices_coexpr <- reactive({
    req(input$subset_by_coexpr)

    vals <- as.character(cell_tbl[[input$subset_by_coexpr]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  observeEvent(input$select_all_groups_coexpr, {
    req(subset_open_coexpr(), input$subset_by_coexpr)
    updateCheckboxGroupInput(session, "subset_values_coexpr", selected = subset_group_choices_coexpr())
  })

  observeEvent(input$deselect_all_groups_coexpr, {
    req(subset_open_coexpr(), input$subset_by_coexpr)
    updateCheckboxGroupInput(session, "subset_values_coexpr", selected = character(0))
  })

  subset_group_choices_violin <- reactive({
    req(input$violin_x_by)

    vals <- as.character(cell_tbl[[input$violin_x_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  observeEvent(input$select_all_groups_violin, {
    req(subset_open_violin(), input$violin_x_by)
    updateCheckboxGroupInput(session, "subset_values_violin", selected = subset_group_choices_violin())
  })

  observeEvent(input$deselect_all_groups_violin, {
    req(subset_open_violin(), input$violin_x_by)
    updateCheckboxGroupInput(session, "subset_values_violin", selected = character(0))
  })

  subset_group_choices_prop <- reactive({
    req(input$prop_x_by)

    vals <- as.character(cell_tbl[[input$prop_x_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    get_discrete_levels(input$prop_x_by, vals)
  })

  observeEvent(input$select_all_groups_prop, {
    req(subset_open_prop(), input$prop_x_by)
    updateCheckboxGroupInput(session, "subset_values_prop", selected = subset_group_choices_prop())
  })

  observeEvent(input$deselect_all_groups_prop, {
    req(subset_open_prop(), input$prop_x_by)
    updateCheckboxGroupInput(session, "subset_values_prop", selected = character(0))
  })

  subset_group_choices_motif <- reactive({
    req(input$group_by_motif)

    vals <- as.character(cell_tbl[[input$group_by_motif]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  subset_group_choices_ridge <- reactive({
    req(input$group_by_ridge)

    vals <- as.character(cell_tbl[[input$group_by_ridge]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  observeEvent(input$select_all_groups_motif, {
    req(subset_open_motif(), input$group_by_motif)
    updateCheckboxGroupInput(session, "subset_values_motif", selected = subset_group_choices_motif())
  })

  observeEvent(input$deselect_all_groups_motif, {
    req(subset_open_motif(), input$group_by_motif)
    updateCheckboxGroupInput(session, "subset_values_motif", selected = character(0))
  })

  observeEvent(input$select_all_groups_ridge, {
    req(subset_open_ridge(), input$group_by_ridge)
    updateCheckboxGroupInput(session, "subset_values_ridge", selected = subset_group_choices_ridge())
  })

  observeEvent(input$deselect_all_groups_ridge, {
    req(subset_open_ridge(), input$group_by_ridge)
    updateCheckboxGroupInput(session, "subset_values_ridge", selected = character(0))
  })

  subset_group_choices_volcano <- reactive({
    req(input$group_by_volcano)

    vals <- as.character(cell_tbl[[input$group_by_volcano]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    natural_sort_values(vals)
  })

  output$violin_group_order_ui <- renderUI({
    req(input$violin_x_by)
    dfp <- filtered_cell_tbl_violin()
    vals <- as.character(dfp[[input$violin_x_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$violin_x_by, vals)
    groups <- apply_custom_order(groups, violin_group_order_state())
    build_group_order_ui("violin_group_order", "Group order:", groups, input$violin_group_order_select)
  })

  output$prop_group_order_ui <- renderUI({
    req(input$prop_x_by)
    dfp <- filtered_cell_tbl_prop()
    vals <- as.character(dfp[[input$prop_x_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$prop_x_by, vals)
    groups <- apply_custom_order(groups, prop_x_order_state())
    build_group_order_ui("prop_x_order", "X-axis group order:", groups, input$prop_x_order_select)
  })

  output$prop_fill_order_ui <- renderUI({
    req(input$prop_fill_by)
    dfp <- filtered_cell_tbl_prop()
    vals <- as.character(dfp[[input$prop_fill_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$prop_fill_by, vals)
    groups <- apply_custom_order(groups, prop_fill_order_state())
    build_group_order_ui("prop_fill_order", "Stack / legend order:", groups, input$prop_fill_order_select)
  })

  output$motif_group_order_ui <- renderUI({
    req(input$group_by_motif)
    dfp <- filtered_cell_tbl_motif()
    vals <- as.character(dfp[[input$group_by_motif]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$group_by_motif, vals)
    groups <- apply_custom_order(groups, motif_group_order_state())
    build_group_order_ui("motif_group_order", "Group order:", groups, input$motif_group_order_select)
  })

  observe({
    req(input$violin_x_by)
    vals <- as.character(filtered_cell_tbl_violin()[[input$violin_x_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$violin_x_by, vals)
    violin_group_order_state(apply_custom_order(groups, violin_group_order_state()))
  })

  observe({
    req(input$prop_x_by)
    vals <- as.character(filtered_cell_tbl_prop()[[input$prop_x_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$prop_x_by, vals)
    prop_x_order_state(apply_custom_order(groups, prop_x_order_state()))
  })

  observe({
    req(input$prop_fill_by)
    vals <- as.character(filtered_cell_tbl_prop()[[input$prop_fill_by]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$prop_fill_by, vals)
    prop_fill_order_state(apply_custom_order(groups, prop_fill_order_state()))
  })

  observe({
    req(input$group_by_motif)
    vals <- as.character(filtered_cell_tbl_motif()[[input$group_by_motif]])
    vals <- vals[!is.na(vals) & nzchar(vals)]
    groups <- get_discrete_levels(input$group_by_motif, vals)
    motif_group_order_state(apply_custom_order(groups, motif_group_order_state()))
  })

  observeEvent(input$violin_group_order_top, {
    violin_group_order_state(move_group_order_item(violin_group_order_state(), input$violin_group_order_select, "top"))
  }, ignoreInit = TRUE)
  observeEvent(input$violin_group_order_up, {
    violin_group_order_state(move_group_order_item(violin_group_order_state(), input$violin_group_order_select, "up"))
  }, ignoreInit = TRUE)
  observeEvent(input$violin_group_order_down, {
    violin_group_order_state(move_group_order_item(violin_group_order_state(), input$violin_group_order_select, "down"))
  }, ignoreInit = TRUE)
  observeEvent(input$violin_group_order_bottom, {
    violin_group_order_state(move_group_order_item(violin_group_order_state(), input$violin_group_order_select, "bottom"))
  }, ignoreInit = TRUE)
  observeEvent(input$violin_group_order_reset, {
    violin_group_order_state(character(0))
  }, ignoreInit = TRUE)

  observeEvent(input$prop_x_order_top, {
    prop_x_order_state(move_group_order_item(prop_x_order_state(), input$prop_x_order_select, "top"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_x_order_up, {
    prop_x_order_state(move_group_order_item(prop_x_order_state(), input$prop_x_order_select, "up"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_x_order_down, {
    prop_x_order_state(move_group_order_item(prop_x_order_state(), input$prop_x_order_select, "down"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_x_order_bottom, {
    prop_x_order_state(move_group_order_item(prop_x_order_state(), input$prop_x_order_select, "bottom"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_x_order_reset, {
    prop_x_order_state(character(0))
  }, ignoreInit = TRUE)

  observeEvent(input$prop_fill_order_top, {
    prop_fill_order_state(move_group_order_item(prop_fill_order_state(), input$prop_fill_order_select, "top"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_fill_order_up, {
    prop_fill_order_state(move_group_order_item(prop_fill_order_state(), input$prop_fill_order_select, "up"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_fill_order_down, {
    prop_fill_order_state(move_group_order_item(prop_fill_order_state(), input$prop_fill_order_select, "down"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_fill_order_bottom, {
    prop_fill_order_state(move_group_order_item(prop_fill_order_state(), input$prop_fill_order_select, "bottom"))
  }, ignoreInit = TRUE)
  observeEvent(input$prop_fill_order_reset, {
    prop_fill_order_state(character(0))
  }, ignoreInit = TRUE)

  observeEvent(input$motif_group_order_top, {
    motif_group_order_state(move_group_order_item(motif_group_order_state(), input$motif_group_order_select, "top"))
  }, ignoreInit = TRUE)
  observeEvent(input$motif_group_order_up, {
    motif_group_order_state(move_group_order_item(motif_group_order_state(), input$motif_group_order_select, "up"))
  }, ignoreInit = TRUE)
  observeEvent(input$motif_group_order_down, {
    motif_group_order_state(move_group_order_item(motif_group_order_state(), input$motif_group_order_select, "down"))
  }, ignoreInit = TRUE)
  observeEvent(input$motif_group_order_bottom, {
    motif_group_order_state(move_group_order_item(motif_group_order_state(), input$motif_group_order_select, "bottom"))
  }, ignoreInit = TRUE)
  observeEvent(input$motif_group_order_reset, {
    motif_group_order_state(character(0))
  }, ignoreInit = TRUE)

  observeEvent(input$select_all_groups_volcano, {
    req(subset_open_volcano(), input$group_by_volcano)
    updateCheckboxGroupInput(session, "subset_values_volcano", selected = subset_group_choices_volcano())
  })

  observeEvent(input$deselect_all_groups_volcano, {
    req(subset_open_volcano(), input$group_by_volcano)
    updateCheckboxGroupInput(session, "subset_values_volcano", selected = character(0))
  })

  observeEvent(input$select_all_tracks, {
    req(subset_open_track())
    updateCheckboxGroupInput(session, "track_subset_values", selected = as.character(track_info$track))
  })

  observeEvent(input$deselect_all_tracks, {
    req(subset_open_track())
    updateCheckboxGroupInput(session, "track_subset_values", selected = character(0))
  })

  update_feature_selectize <- function(input_id, matrix_type, default_index = 1L, preferred_feature = NULL,
                                       random_default = FALSE) {
    req(matrix_type)
    feature_names <- rownames(mat_list[[matrix_type]])
    req(!is.null(feature_names), length(feature_names) > 0)

    default_index <- max(1L, min(default_index, length(feature_names)))
    default_feature <- if (isTRUE(random_default)) sample(feature_names, size = 1) else feature_names[default_index]
    if (!is.null(preferred_feature) && preferred_feature %in% feature_names) {
      default_feature <- preferred_feature
    }

    current_feature <- isolate(input[[input_id]])
    selected_feature <- if (!is.null(current_feature) && current_feature %in% feature_names) {
      current_feature
    } else {
      default_feature
    }

    updateSelectizeInput(session, input_id,
                         choices = feature_names,
                         selected = selected_feature,
                         server = TRUE)
  }

  output$feature_selector <- renderUI({
    mat <- mat_list[[input$matrix_type]]
    rn <- rownames(mat)

    if (is.null(rn)) {
      textInput("feature_name",
                "Feature (use idx:<row_number>):",
                value = "idx:1")
    } else {
      selected_feature <- isolate(input$feature_name)
      if (is.null(selected_feature) || !(selected_feature %in% rn)) {
        selected_feature <- sample(rn, size = 1)
      }
      selectizeInput(
        "feature_name", "Feature:",
        choices = stats::setNames(selected_feature, selected_feature),
        selected = selected_feature,
        options = list(
          maxOptions = 2000,
          openOnFocus = TRUE,
          preload = TRUE
        )
      )
    }
  })

  output$violin_y_selector_ui <- renderUI({
    if (identical(input$violin_y_type, "feature")) {
      div(
        class = "form-group shiny-input-container",
        tags$label(`for` = "feature_name_violin", "Cell Info / Feature name (Y-axis):")
      )
    } else {
      cont_choices <- continuous_meta_choices()
      if (length(cont_choices) == 0) {
        return(tags$p("No numeric cell information columns are available.", style = "color: #b33;"))
      }
      default_choice <- if ("TSSEnrichment" %in% cont_choices) "TSSEnrichment" else cont_choices[1]
      selectInput("violin_y_cellinfo", "Cell Info / Feature name (Y-axis):",
                  choices = cont_choices,
                  selected = default_choice)
    }
  })

  output$feature_selector_violin <- renderUI({
    mat <- mat_list[[input$matrix_type_violin]]
    rn <- rownames(mat)

    if (is.null(rn)) {
      selectizeInput(
        "feature_name_violin", "Feature:",
        choices = "idx:1",
        selected = "idx:1",
        options = list(maxOptions = 2000)
      )
    } else {
      selectizeInput(
        "feature_name_violin", "Feature:",
        choices = NULL,
        selected = NULL,
        options = list(
          maxOptions = 2000,
          placeholder = if (identical(input$matrix_type_violin, "Peak")) {
            "Scroll or search peaks, e.g. chr1:1000-1500"
          } else {
            "Scroll or search features"
          }
        )
      )
    }
  })

  output$feature_selector_coexpr_1 <- renderUI({
    mat <- mat_list[[input$matrix_type_coexpr]]
    rn <- rownames(mat)

    if (is.null(rn)) {
      textInput("feature_name_coexpr_1",
                "Feature 1 (use idx:<row_number>):",
                value = "idx:1")
    } else {
      current_feature_1 <- isolate(input$feature_name_coexpr_1)
      current_feature_2 <- isolate(input$feature_name_coexpr_2)
      random_features <- sample(rn, size = min(2, length(rn)))
      default_feature_1 <- random_features[1]
      default_feature_2 <- if (length(random_features) > 1) random_features[2] else random_features[1]
      selected_feature_1 <- if (!is.null(current_feature_1) && current_feature_1 %in% rn) current_feature_1 else default_feature_1
      if (!is.null(current_feature_2) && current_feature_2 %in% rn && identical(selected_feature_1, current_feature_2) && length(rn) > 1) {
        selected_feature_1 <- default_feature_1
      }
      selectizeInput(
        "feature_name_coexpr_1", "Feature 1:",
        choices = stats::setNames(selected_feature_1, selected_feature_1),
        selected = selected_feature_1,
        options = list(
          maxOptions = 2000,
          openOnFocus = TRUE,
          preload = TRUE
        )
      )
    }
  })

  output$feature_selector_coexpr_2 <- renderUI({
    mat <- mat_list[[input$matrix_type_coexpr]]
    rn <- rownames(mat)

    if (is.null(rn)) {
      textInput("feature_name_coexpr_2",
                "Feature 2 (use idx:<row_number>):",
                value = "idx:1")
    } else {
      current_feature_1 <- isolate(input$feature_name_coexpr_1)
      current_feature_2 <- isolate(input$feature_name_coexpr_2)
      random_features <- sample(rn, size = min(2, length(rn)))
      default_feature_1 <- random_features[1]
      default_feature_2 <- if (length(random_features) > 1) random_features[2] else random_features[1]
      selected_feature_2 <- if (!is.null(current_feature_2) && current_feature_2 %in% rn) current_feature_2 else default_feature_2
      if (!is.null(current_feature_1) && current_feature_1 %in% rn && identical(selected_feature_2, current_feature_1) && length(rn) > 1) {
        alternatives <- setdiff(rn, current_feature_1)
        selected_feature_2 <- alternatives[1]
      }
      selectizeInput(
        "feature_name_coexpr_2", "Feature 2:",
        choices = stats::setNames(selected_feature_2, selected_feature_2),
        selected = selected_feature_2,
        options = list(
          maxOptions = 2000,
          openOnFocus = TRUE,
          preload = TRUE
        )
      )
    }
  })

  observeEvent(input$matrix_type, {
    req(input$matrix_type)
    feature_names <- rownames(mat_list[[input$matrix_type]])
    req(!is.null(feature_names), length(feature_names) > 0)

    selected_feature <- sample(feature_names, size = 1)
    updateSelectizeInput(session, "feature_name",
                         choices = feature_names,
                         selected = selected_feature,
                         server = TRUE)
  }, ignoreInit = FALSE)

  observe({
    req(!is.null(rownames(mat_list[[input$matrix_type_violin]])))
    update_feature_selectize("feature_name_violin", input$matrix_type_violin, random_default = TRUE)
  })

  observeEvent(input$matrix_type_coexpr, {
    req(input$matrix_type_coexpr)
    feature_names <- rownames(mat_list[[input$matrix_type_coexpr]])
    req(!is.null(feature_names), length(feature_names) > 0)

    random_features <- sample(feature_names, size = min(2, length(feature_names)))
    first_feature <- random_features[1]
    second_feature <- if (length(random_features) > 1) random_features[2] else random_features[1]

    updateSelectizeInput(session, "feature_name_coexpr_1",
                         choices = feature_names,
                         selected = first_feature,
                         server = TRUE)
    updateSelectizeInput(session, "feature_name_coexpr_2",
                         choices = feature_names,
                         selected = second_feature,
                         server = TRUE)
  }, ignoreInit = FALSE)

  filtered_cell_tbl <- reactive({
    if (!subset_open() || is.null(input$color_by)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices()
    }
    dfp <- cell_tbl[cell_tbl[[input$color_by]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_cellinfo_1 <- reactive({
    if (!subset_open_cellinfo_1() || is.null(input$color_by_1)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_cellinfo_1
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_cellinfo_1()
    }
    dfp <- cell_tbl[cell_tbl[[input$color_by_1]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_cellinfo_2 <- reactive({
    if (!subset_open_cellinfo_2() || is.null(input$color_by_2)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_cellinfo_2
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_cellinfo_2()
    }
    dfp <- cell_tbl[cell_tbl[[input$color_by_2]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_coexpr <- reactive({
    if (!subset_open_coexpr() || is.null(input$subset_by_coexpr)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_coexpr
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_coexpr()
    }
    dfp <- cell_tbl[cell_tbl[[input$subset_by_coexpr]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_violin <- reactive({
    if (!subset_open_violin() || is.null(input$violin_x_by)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_violin
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_violin()
    }
    dfp <- cell_tbl[cell_tbl[[input$violin_x_by]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_prop <- reactive({
    if (!subset_open_prop() || is.null(input$prop_x_by)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_prop
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_prop()
    }
    dfp <- cell_tbl[cell_tbl[[input$prop_x_by]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_motif <- reactive({
    if (!subset_open_motif() || is.null(input$group_by_motif)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_motif
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_motif()
    }
    dfp <- cell_tbl[cell_tbl[[input$group_by_motif]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_ridge <- reactive({
    if (!subset_open_ridge() || is.null(input$group_by_ridge)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_ridge
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_ridge()
    }
    dfp <- cell_tbl[cell_tbl[[input$group_by_ridge]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  filtered_cell_tbl_volcano <- reactive({
    if (!subset_open_volcano() || is.null(input$group_by_volcano)) {
      return(cell_tbl)
    }

    selected_groups <- input$subset_values_volcano
    if (is.null(selected_groups)) {
      selected_groups <- subset_group_choices_volcano()
    }
    dfp <- cell_tbl[cell_tbl[[input$group_by_volcano]] %in% selected_groups, , drop = FALSE]
    dfp
  })

  cellinfo_custom_colors <- reactive({
    req(input$color_by)
    allowed_groups <- natural_sort_values(filtered_cell_tbl()[[input$color_by]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    parse_custom_group_colors(input$cellinfo_palette_custom_state, allowed_groups)
  })

  cellinfo_custom_colors_1 <- reactive({
    req(input$color_by_1)
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_1()[[input$color_by_1]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    parse_custom_group_colors(input$cellinfo_pair_palette_custom_1_state, allowed_groups)
  })

  cellinfo_custom_colors_2 <- reactive({
    req(input$color_by_2)
    allowed_groups <- natural_sort_values(filtered_cell_tbl_cellinfo_2()[[input$color_by_2]])
    allowed_groups <- allowed_groups[!is.na(allowed_groups) & nzchar(allowed_groups)]
    parse_custom_group_colors(input$cellinfo_pair_palette_custom_2_state, allowed_groups)
  })

  make_palette_discrete_colors <- function(values, palette_name = NULL) {
    lv <- natural_sort_values(values)
    if (length(lv) == 0) {
      return(setNames(character(0), character(0)))
    }

    if (is.null(palette_name) || !(palette_name %in% names(archr_palettes))) {
      return(make_discrete_colors(lv))
    }

    cols <- grDevices::colorRampPalette(unname(archr_palettes[[palette_name]]))(length(lv))
    setNames(cols, lv)
  }

  make_cellinfo_plot <- function(dfp, x, y, col_by, pt_size, label_font_size = 18, show_cluster_labels = FALSE, palette_name = NULL,
                                 highlight_by = NULL, highlight_values = NULL, custom_colors = NULL,
                                 legend_position = "right", legend_direction = "vertical",
                                 legend_nrow = NULL, legend_text_size = 15) {
    publishable_theme <- theme_classic(base_size = 18) +
      theme(
        plot.title = element_text(size = 20, face = "bold"),
        axis.title = element_text(size = 22, face = "bold"),
        axis.text = element_text(size = 16, color = "black"),
        legend.title = element_text(size = legend_text_size + 3, face = "bold"),
        legend.text = element_text(size = legend_text_size),
        strip.text = element_text(size = 18, face = "bold"),
        legend.position = legend_position,
        legend.direction = legend_direction,
        legend.key.height = grid::unit(0.8, "cm"),
        legend.key.width = grid::unit(0.8, "cm")
      )

    dfp[[col_by]] <- as.factor(dfp[[col_by]])
    cols <- make_palette_discrete_colors(levels(dfp[[col_by]]), palette_name)
    if (!is.null(custom_colors) && length(custom_colors) > 0) {
      overlap <- intersect(names(custom_colors), names(cols))
      cols[overlap] <- custom_colors[overlap]
    }
    highlight_active <- !is.null(highlight_by) &&
      highlight_by %in% colnames(dfp) &&
      length(highlight_values %||% character(0)) > 0

    legend_guide <- guide_legend(
      override.aes = list(size = 4.2, alpha = 1),
      nrow = legend_nrow,
      byrow = TRUE
    )

    if (highlight_active) {
      dfp$highlight_cell <- as.character(dfp[[highlight_by]]) %in% as.character(highlight_values)
      df_highlight <- dfp[dfp$highlight_cell, , drop = FALSE]
      if (nrow(df_highlight) > 0) {
        df_highlight[[col_by]] <- as.factor(df_highlight[[col_by]])
      }

      p <- ggplot(dfp, aes(x = .data[[x]], y = .data[[y]])) +
        geom_point(color = "grey82", size = pt_size, alpha = 0.55) +
        {
          if (nrow(df_highlight) > 0) {
            geom_point(
              data = df_highlight,
              aes(color = .data[[col_by]]),
              size = pt_size,
              alpha = 0.95
            )
          }
        } +
        scale_color_manual(values = cols) +
        guides(color = legend_guide) +
        publishable_theme +
        labs(color = col_by, x = toupper(x), y = toupper(y))

      add_group_labels(p, df_highlight, x, y, col_by, show_cluster_labels, label_font_size)
    } else {
      p <- ggplot(dfp, aes(x = .data[[x]], y = .data[[y]], color = .data[[col_by]])) +
        geom_point(size = pt_size, alpha = 0.9) +
        scale_color_manual(values = cols) +
        guides(color = legend_guide) +
        publishable_theme +
        labs(color = col_by, x = toupper(x), y = toupper(y))

      add_group_labels(p, dfp, x, y, col_by, show_cluster_labels, label_font_size)
    }
  }

  cellinfo_plot <- reactive({
    x <- "umap1"
    y <- "umap2"
    col_by <- input$color_by

    dfp <- filtered_cell_tbl()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))
    n_groups <- length(unique(as.character(dfp[[col_by]])))
    legend_nrow <- max(1L, ceiling(n_groups / 4))
    make_cellinfo_plot(dfp, x, y, col_by, input$pt_size %||% 0.6, input$cellfeature_font_size %||% 18, input$cellfeature_label_clusters %||% FALSE, input$cellinfo_palette %||% "Original",
                       custom_colors = cellinfo_custom_colors(),
                       legend_position = "top", legend_direction = "horizontal",
                       legend_nrow = legend_nrow,
                       legend_text_size = input$cellfeature_legend_text_size %||% 15)
  })

  cellinfo_plot_display <- reactive({
    cellinfo_plot() + theme(legend.position = "none")
  })

  cellinfo_legend_plot <- reactive({
    legend <- cowplot::get_legend(cellinfo_plot())
    cowplot::ggdraw(legend)
  })

  cellinfo_legend_height <- reactive({
    req(input$color_by)
    dfp <- filtered_cell_tbl()
    n_groups <- length(unique(as.character(dfp[[input$color_by]])))
    legend_rows <- max(1L, ceiling(n_groups / 4))
    legend_text_size <- input$cellfeature_legend_text_size %||% 15
    26 + (legend_rows * (legend_text_size + 18))
  })

  feature_plot <- reactive({
    req(input$matrix_type)
    req(input$feature_name)
    feature_palette <- get_continuous_palette("White-Red")

    x <- "umap1"
    y <- "umap2"

    mat <- mat_list[[input$matrix_type]]
    feat <- input$feature_name

    dfp <- filtered_cell_tbl()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))

    feature_values <- get_feature_values(mat, feat)
    dfp$feature_value <- feature_values[match(dfp$cell, colnames(mat))]
    dfp$display_value <- scale_feature_values(dfp$feature_value, input$matrix_type)

    p <- ggplot(dfp, aes(x = .data[[x]], y = .data[[y]])) +
      geom_point(color = "grey85", size = 0.5, alpha = 1) +
      geom_point(aes(color = display_value),
                 size = input$pt_size %||% 0.6, alpha = 0.95) +
      scale_color_gradientn(colors = feature_palette, na.value = "grey85") +
      theme_classic(base_size = 18) +
      theme(
        plot.title = element_text(size = 20, face = "bold"),
        axis.title = element_text(size = 22, face = "bold"),
        axis.text = element_text(size = 16, color = "black"),
        legend.title = element_text(size = (input$cellfeature_legend_text_size %||% 15) + 3, face = "bold"),
        legend.text = element_text(size = input$cellfeature_legend_text_size %||% 15),
        legend.position = "top",
        legend.direction = "horizontal"
      ) +
      labs(color = paste(input$matrix_type, feat), x = toupper(x), y = toupper(y))

    p
  })

  feature_plot_display <- reactive({
    feature_plot() + theme(legend.position = "none")
  })

  feature_legend_plot <- reactive({
    legend <- cowplot::get_legend(feature_plot())
    cowplot::ggdraw(legend)
  })

  feature_legend_height <- reactive({
    50 + (input$cellfeature_legend_text_size %||% 15)
  })

  scale_feature_values <- function(values, matrix_type) {
    display_values <- values

    if (all(is.na(display_values))) {
      return(display_values)
    }

    upper_q <- stats::quantile(display_values, probs = 0.99, na.rm = TRUE, names = FALSE)
    if (is.finite(upper_q) && upper_q > 0) {
      display_values <- pmin(display_values, upper_q)
    }

    if (identical(matrix_type, "Motif")) {
      # Motif activity is often compressed near zero, so expand low-range contrast.
      display_values <- sqrt(pmax(display_values, 0))
    }

    display_values
  }

  make_feature_plot <- function(dfp, x, y, matrix_type, feature_name, pt_size) {
    mat <- mat_list[[matrix_type]]
    feature_palette <- get_continuous_palette("White-Red")
    feature_values <- get_feature_values(mat, feature_name)
    dfp$feature_value <- feature_values[match(dfp$cell, colnames(mat))]
    dfp$display_value <- scale_feature_values(dfp$feature_value, matrix_type)

    p <- ggplot(dfp, aes(x = .data[[x]], y = .data[[y]])) +
      geom_point(color = "grey85", size = 0.5, alpha = 1) +
      geom_point(aes(color = display_value),
                 size = pt_size, alpha = 0.95) +
      scale_color_gradientn(colors = feature_palette, na.value = "grey85") +
      theme_classic(base_size = 18) +
      theme(
        plot.title = element_text(size = 20, face = "bold"),
        axis.title = element_text(size = 22, face = "bold"),
        axis.text = element_text(size = 16, color = "black"),
        legend.title = element_text(size = 18, face = "bold"),
        legend.text = element_text(size = 15)
      ) +
      labs(color = paste(matrix_type, feature_name), x = toupper(x), y = toupper(y))

    p
  }

  violin_plot_data <- reactive({
    req(input$violin_x_by, input$violin_y_type)
    dfp <- filtered_cell_tbl_violin()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))

    x_vals <- dfp[[input$violin_x_by]]
    keep <- !is.na(x_vals) & nzchar(as.character(x_vals))
    dfp <- dfp[keep, , drop = FALSE]
    x_vals <- as.character(x_vals[keep])
    validate(need(length(x_vals) > 0, "Selected X-axis cell information has no non-missing values."))

    if (identical(input$violin_y_type, "cellinfo")) {
      req(input$violin_y_cellinfo)
      y_label <- input$violin_y_cellinfo
      y_values <- dfp[[input$violin_y_cellinfo]]
    } else {
      req(input$matrix_type_violin, input$feature_name_violin)
      mat <- mat_list[[input$matrix_type_violin]]
      feature_name <- input$feature_name_violin
      y_values <- get_feature_values(mat, feature_name)[match(dfp$cell, colnames(mat))]
      y_values <- scale_feature_values(y_values, input$matrix_type_violin)
      y_label <- feature_name
    }

    keep_y <- is.finite(y_values)
    dfp <- dfp[keep_y, , drop = FALSE]
    x_vals <- x_vals[keep_y]
    y_values <- as.numeric(y_values[keep_y])
    validate(need(length(y_values) > 0, "No finite values are available for the selected Y-axis data."))

    x_levels <- get_discrete_levels(input$violin_x_by, x_vals)
    x_levels <- apply_custom_order(x_levels, violin_group_order_state())

    plot_df <- data.frame(
      group = factor(x_vals, levels = x_levels),
      value = y_values,
      stringsAsFactors = FALSE
    )

    list(
      plot_df = plot_df,
      y_label = y_label,
      colors = make_discrete_colors(x_levels)
    )
  })

  violin_plot_obj <- reactive({
    dat <- violin_plot_data()
    plot_df <- dat$plot_df
    fs <- get_plot_font_sizes(18)

    p <- ggplot(plot_df, aes(x = group, y = value, fill = group))

    if (identical(input$violin_plot_type, "boxplot")) {
      p <- p + geom_boxplot(width = 0.62, outlier.shape = NA, color = "black", linewidth = 0.55)
    } else {
      p <- p + geom_violin(trim = FALSE, color = "black", linewidth = 0.55)
    }

    if (isTRUE(input$violin_show_points)) {
      p <- p + geom_jitter(width = 0.18, size = 0.55, alpha = 0.28, color = "black")
    }

    p <- p +
      scale_fill_manual(values = dat$colors, guide = "none") +
      theme_classic(base_size = fs$base) +
      theme(
        axis.title = element_text(size = fs$axis, face = "bold"),
        axis.text.x = element_text(size = fs$text + 2, angle = 45, hjust = 1, color = "black"),
        axis.text.y = element_text(size = fs$text + 1, color = "black"),
        plot.title = element_text(size = fs$title, face = "bold")
      ) +
      labs(x = input$violin_x_by, y = dat$y_label)

    if (isTRUE(input$violin_flip)) {
      p <- p +
        coord_flip() +
        theme(axis.text.x = element_text(size = fs$text + 1, angle = 0, hjust = 0.5, color = "black"))
    }

    p
  })

  proportion_plot_data <- reactive({
    req(input$prop_x_by, input$prop_fill_by)
    validate(need(input$prop_x_by != input$prop_fill_by, "Choose two different cell information columns."))

    dfp <- filtered_cell_tbl_prop()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))

    x_vals <- as.character(dfp[[input$prop_x_by]])
    fill_vals <- as.character(dfp[[input$prop_fill_by]])
    keep <- !is.na(x_vals) & nzchar(x_vals) & !is.na(fill_vals) & nzchar(fill_vals)
    x_vals <- x_vals[keep]
    fill_vals <- fill_vals[keep]
    validate(need(length(x_vals) > 0, "No valid group combinations remain after filtering."))

    x_levels <- get_discrete_levels(input$prop_x_by, x_vals)
    fill_levels <- get_discrete_levels(input$prop_fill_by, fill_vals)
    x_levels <- apply_custom_order(x_levels, prop_x_order_state())
    fill_levels <- apply_custom_order(fill_levels, prop_fill_order_state())

    count_df <- as.data.frame(table(
      factor(x_vals, levels = x_levels),
      factor(fill_vals, levels = fill_levels)
    ), stringsAsFactors = FALSE)
    colnames(count_df) <- c("x_group", "fill_group", "count")
    count_df$count <- as.numeric(count_df$count)
    count_df$total <- ave(count_df$count, count_df$x_group, FUN = sum)
    count_df$proportion <- ifelse(count_df$total > 0, count_df$count / count_df$total, 0)

    count_df$x_group <- factor(as.character(count_df$x_group), levels = x_levels)
    count_df$fill_group <- factor(as.character(count_df$fill_group), levels = fill_levels)

    list(
      plot_df = count_df,
      fill_colors = make_discrete_colors(fill_levels)
    )
  })

  proportion_plot_obj <- reactive({
    dat <- proportion_plot_data()
    plot_df <- dat$plot_df
    y_var <- if (identical(input$prop_value_type, "count")) "count" else "proportion"
    fs <- get_plot_font_sizes(18)

    p <- ggplot(plot_df, aes(x = x_group, y = .data[[y_var]], fill = fill_group)) +
      geom_col(width = 0.9, color = "white", linewidth = 0.7) +
      scale_fill_manual(values = dat$fill_colors) +
      theme_classic(base_size = fs$base) +
      theme(
        axis.title = element_text(size = fs$axis, face = "bold"),
        axis.text.x = element_text(size = fs$text + 2, angle = 45, hjust = 1, color = "black"),
        axis.text.y = element_text(size = fs$text + 1, color = "black"),
        legend.title = element_text(size = fs$legend_title, face = "bold"),
        legend.text = element_text(size = fs$legend_text + 3)
      ) +
      labs(
        x = input$prop_x_by,
        y = if (identical(input$prop_value_type, "count")) "Cell numbers" else "Cell Proportion (%)",
        fill = input$prop_fill_by
      )

    if (identical(input$prop_value_type, "proportion")) {
      p <- p +
        scale_y_continuous(labels = function(x) sprintf("%g", x * 100))
    }

    if (isTRUE(input$prop_flip)) {
      p <- p +
        coord_flip() +
        theme(axis.text.x = element_text(size = fs$text + 1, angle = 0, hjust = 0.5, color = "black"))
    }

    p
  })

  normalize_feature_values <- function(values) {
    norm_values <- values
    norm_values[!is.finite(norm_values)] <- NA_real_

    max_val <- suppressWarnings(max(norm_values, na.rm = TRUE))
    if (!is.finite(max_val) || max_val <= 0) {
      return(rep(0, length(norm_values)))
    }

    norm_values <- pmax(norm_values, 0) / max_val
    norm_values[is.na(norm_values)] <- 0
    pmin(norm_values, 1)
  }

  blend_coexpression_colors <- function(feature_1, feature_2,
                                        base_color = "#d9d9d9",
                                        feature_1_color = "#ff2b2b",
                                        feature_2_color = "#2b44ff") {
    base_rgb <- grDevices::col2rgb(base_color) / 255
    f1_rgb <- grDevices::col2rgb(feature_1_color) / 255
    f2_rgb <- grDevices::col2rgb(feature_2_color) / 255

    base_weight <- pmax(0, 1 - pmax(feature_1, feature_2))
    denom <- base_weight + feature_1 + feature_2
    denom[denom == 0] <- 1

    red <- (base_weight * base_rgb[1] + feature_1 * f1_rgb[1] + feature_2 * f2_rgb[1]) / denom
    green <- (base_weight * base_rgb[2] + feature_1 * f1_rgb[2] + feature_2 * f2_rgb[2]) / denom
    blue <- (base_weight * base_rgb[3] + feature_1 * f1_rgb[3] + feature_2 * f2_rgb[3]) / denom

    grDevices::rgb(red, green, blue)
  }

  coexpression_plot_data <- reactive({
    req(input$matrix_type_coexpr, input$feature_name_coexpr_1, input$feature_name_coexpr_2)

    dfp <- filtered_cell_tbl_coexpr()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))

    mat <- mat_list[[input$matrix_type_coexpr]]
    feature_1_name <- input$feature_name_coexpr_1
    feature_2_name <- input$feature_name_coexpr_2

    feature_1_raw <- get_feature_values(mat, feature_1_name)
    feature_2_raw <- get_feature_values(mat, feature_2_name)

    dfp$feature_1_raw <- feature_1_raw[match(dfp$cell, colnames(mat))]
    dfp$feature_2_raw <- feature_2_raw[match(dfp$cell, colnames(mat))]

    dfp$feature_1_display <- scale_feature_values(dfp$feature_1_raw, input$matrix_type_coexpr)
    dfp$feature_2_display <- scale_feature_values(dfp$feature_2_raw, input$matrix_type_coexpr)
    dfp$feature_1_norm <- normalize_feature_values(dfp$feature_1_display)
    dfp$feature_2_norm <- normalize_feature_values(dfp$feature_2_display)
    dfp$coexpr_color <- blend_coexpression_colors(dfp$feature_1_norm, dfp$feature_2_norm)

    list(
      plot_df = dfp,
      feature_1_name = feature_1_name,
      feature_2_name = feature_2_name
    )
  })

  coexpression_plot_obj <- reactive({
    dat <- coexpression_plot_data()
    dfp <- dat$plot_df
    p <- ggplot(dfp, aes(x = umap1, y = umap2)) +
      geom_point(color = "grey85", size = 0.45, alpha = 0.9) +
      geom_point(color = dfp$coexpr_color, size = input$pt_size_coexpr %||% 0.65, alpha = 0.95) +
      theme_classic(base_size = 18) +
      theme(
        axis.title = element_text(size = 22, face = "bold"),
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        legend.position = "none"
      ) +
      labs(x = "UMAP1", y = "UMAP2")
    p
  })

  coexpression_legend_plot_obj <- reactive({
    dat <- coexpression_plot_data()
    dfp <- dat$plot_df
    feature_1_name <- dat$feature_1_name
    feature_2_name <- dat$feature_2_name

    legend_df <- expand.grid(
      feature_1 = seq(0, 1, length.out = 60),
      feature_2 = seq(0, 1, length.out = 60)
    )
    legend_df$fill <- blend_coexpression_colors(legend_df$feature_1, legend_df$feature_2)

    feature_1_limit <- suppressWarnings(max(dfp$feature_1_display, na.rm = TRUE))
    feature_2_limit <- suppressWarnings(max(dfp$feature_2_display, na.rm = TRUE))
    feature_1_limit <- if (is.finite(feature_1_limit) && feature_1_limit > 0) feature_1_limit else 0
    feature_2_limit <- if (is.finite(feature_2_limit) && feature_2_limit > 0) feature_2_limit else 0

    format_limit_label <- function(value) {
      format(signif(value, 3), trim = TRUE, scientific = FALSE)
    }

    fs <- get_plot_font_sizes(18)
    ggplot(legend_df, aes(x = feature_1, y = feature_2)) +
      geom_raster(fill = legend_df$fill) +
      scale_x_continuous(
        limits = c(0, 1),
        breaks = c(0, 1),
        labels = c(paste0("low (0)"), paste0("high (", format_limit_label(feature_1_limit), ")")),
        expand = c(0, 0)
      ) +
      scale_y_continuous(
        limits = c(0, 1),
        breaks = c(0, 1),
        labels = c(paste0("low (0)"), paste0("high (", format_limit_label(feature_2_limit), ")")),
        expand = c(0, 0)
      ) +
      coord_fixed() +
      theme_classic(base_size = fs$base - 2) +
      theme(
        axis.title.x = element_text(size = fs$legend_title, face = "bold"),
        axis.title.y = element_text(size = fs$legend_title, face = "bold"),
        axis.text = element_text(size = fs$legend_text, color = "black"),
        legend.position = "none"
      ) +
      labs(x = feature_1_name, y = feature_2_name)
  })

  coexpression_summary_table_data <- reactive({
    dat <- coexpression_plot_data()
    dfp <- dat$plot_df

    feature_1_positive <- !is.na(dfp$feature_1_raw) & dfp$feature_1_raw > 0
    feature_2_positive <- !is.na(dfp$feature_2_raw) & dfp$feature_2_raw > 0
    total_cells <- nrow(dfp)

    summary_df <- data.frame(
      `expression > 0` = c("both", dat$feature_1_name, dat$feature_2_name, "none"),
      nCells = c(
        sum(feature_1_positive & feature_2_positive),
        sum(feature_1_positive & !feature_2_positive),
        sum(!feature_1_positive & feature_2_positive),
        sum(!feature_1_positive & !feature_2_positive)
      ),
      stringsAsFactors = FALSE
    )
    summary_df$percent <- round(summary_df$nCells / total_cells * 100, 2)
    summary_df
  })

  parse_motif_list <- function(text) {
    if (is.null(text) || !nzchar(trimws(text))) {
      return(character(0))
    }

    motifs <- unlist(strsplit(text, "[,;\n]+"))
    motifs <- trimws(motifs)
    motifs <- motifs[nzchar(motifs)]
    unique(motifs)
  }

  get_group_levels <- function(values) {
    if (is.factor(values)) {
      present <- as.character(values)
      lv <- levels(values)
      lv[lv %in% present]
    } else {
      unique(as.character(values))
    }
  }

  build_density_curve <- function(values, n = 256L) {
    vals <- values[is.finite(values)]
    if (length(vals) == 0) {
      return(NULL)
    }

    if (length(unique(vals)) < 2) {
      center <- vals[1]
      spread <- max(0.05, abs(center) * 0.08, stats::sd(vals, na.rm = TRUE))
      x <- seq(center - spread * 4, center + spread * 4, length.out = n)
      y <- stats::dnorm(x, mean = center, sd = spread)
      return(data.frame(x = x, density = y))
    }

    dens <- stats::density(vals, n = n, na.rm = TRUE)
    data.frame(x = dens$x, density = dens$y)
  }

  make_single_ridge_plot <- function(feature_name, feature_df, group_levels, group_colors) {
    baseline_positions <- rev(seq_along(group_levels))
    names(baseline_positions) <- group_levels

    ridge_pieces <- lapply(group_levels, function(group_name) {
      group_values <- feature_df$value[feature_df$group == group_name]
      dens_df <- build_density_curve(group_values)
      if (is.null(dens_df)) {
        return(NULL)
      }

      dens_df$group <- group_name
      dens_df$baseline <- baseline_positions[[group_name]]
      dens_df
    })
    ridge_df <- dplyr::bind_rows(ridge_pieces)

    validate(need(nrow(ridge_df) > 0, paste0("No finite values available for ", feature_name, ".")))

    ridge_df <- ridge_df %>%
      dplyr::group_by(group) %>%
      dplyr::mutate(
        scaled_density = density / max(density, na.rm = TRUE) * 0.98
      ) %>%
      dplyr::ungroup()
    ridge_df$ymax <- ridge_df$baseline + ridge_df$scaled_density
    ridge_df$group <- factor(ridge_df$group, levels = group_levels)

    ggplot(ridge_df, aes(x = x)) +
      geom_hline(yintercept = baseline_positions, color = "black", linewidth = 0.35) +
      geom_ribbon(aes(ymin = baseline, ymax = ymax, fill = group, group = group), color = NA, alpha = 1) +
      geom_line(aes(y = ymax, group = group), color = "black", linewidth = 0.95) +
      scale_fill_manual(values = group_colors, guide = "none") +
      scale_y_continuous(
        breaks = unname(baseline_positions),
        labels = rep("", length(baseline_positions)),
        expand = expansion(mult = c(0.01, 0.02))
      ) +
      theme_classic(base_size = 18) +
      theme(
        plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
        axis.title = element_blank(),
        axis.text.x = element_text(size = 13, color = "black"),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        legend.position = "none",
        panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
        plot.margin = grid::unit(c(2, 3, 2, 1), "pt")
      ) +
      labs(title = feature_name)
  }

  make_ridge_label_plot <- function(group_levels) {
    baseline_positions <- rev(seq_along(group_levels))

    ggplot(data.frame(group = group_levels, y = baseline_positions), aes(x = 1, y = y)) +
      geom_text(aes(label = group), hjust = 1, size = 6, family = "Arial") +
      scale_y_continuous(
        breaks = baseline_positions,
        labels = rep("", length(baseline_positions)),
        expand = expansion(mult = c(0.01, 0.02))
      ) +
      coord_cartesian(xlim = c(0.2, 1.02), clip = "off") +
      theme_void() +
      theme(
        plot.margin = grid::unit(c(32, 4, 18, 2), "pt")
      )
  }

  ridge_plot_data <- reactive({
    req(input$group_by_ridge)

    features_requested <- parse_motif_list(input$ridge_list)
    validate(
      need(length(features_requested) > 0, "Select at least one feature."),
      need(length(features_requested) <= 12, "Please select no more than 12 features.")
    )

    dfp <- filtered_cell_tbl_ridge()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))

    group_vals <- dfp[[input$group_by_ridge]]
    keep <- !is.na(group_vals) & nzchar(as.character(group_vals))
    dfp <- dfp[keep, , drop = FALSE]
    group_vals <- group_vals[keep]

    validate(need(length(group_vals) > 0, "Selected grouping column has no non-missing values in the current subset."))

    mat <- mat_list[["Motif"]]
    features_available <- rownames(mat)
    features <- features_requested[features_requested %in% features_available]
    validate(need(length(features) > 0, "None of the selected features were found in the Motif matrix."))

    cell_idx <- match(dfp$cell, colnames(mat))
    feature_idx <- match(features, rownames(mat))
    expr_mat <- as.matrix(mat[feature_idx, cell_idx, drop = FALSE])
    if (is.null(dim(expr_mat))) {
      expr_mat <- matrix(expr_mat, nrow = 1, dimnames = list(features, dfp$cell))
    }

    group_levels <- get_group_levels(group_vals)
    group_levels <- group_levels[group_levels %in% as.character(group_vals)]
    validate(need(length(group_levels) > 0, "No groups are available to plot."))

    feature_frames <- lapply(seq_along(features), function(i) {
      values <- scale_feature_values(as.numeric(expr_mat[i, ]), "Motif")
      data.frame(
        feature = features[i],
        group = as.character(group_vals),
        value = values,
        stringsAsFactors = FALSE
      )
    })

    plot_df <- dplyr::bind_rows(feature_frames)
    plot_df$group <- factor(plot_df$group, levels = group_levels)

    list(
      plot_df = plot_df,
      features = features,
      group_levels = group_levels,
      group_colors = make_discrete_colors(group_levels)
    )
  })

  ridge_plot_obj <- reactive({
    dat <- ridge_plot_data()
    plot_df <- dat$plot_df
    plot_df$feature <- factor(plot_df$feature, levels = dat$features)
    plot_df$group <- factor(plot_df$group, levels = dat$group_levels)

    ggplot(plot_df, aes(x = value, y = group, fill = group)) +
      ggridges::geom_density_ridges(
        scale = 2.6,
        alpha = 1,
        linewidth = 0.65,
        rel_min_height = 0.001,
        panel_scaling = TRUE,
        draw_baseline = FALSE,
        color = "black"
      ) +
      facet_wrap(~feature, nrow = 1, scales = "free_x") +
      scale_fill_manual(values = dat$group_colors, guide = "none") +
      scale_y_discrete(expand = expansion(mult = c(0.01, 0.08))) +
      theme_classic(base_size = 18) +
      theme(
        axis.title = element_blank(),
        axis.text.x = element_text(size = 13, color = "black"),
        axis.text.y = element_text(size = 15, color = "black"),
        axis.ticks.y = element_blank(),
        legend.position = "none",
        strip.background = element_blank(),
        strip.text = element_text(size = 22, face = "bold"),
        panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
        panel.spacing.x = grid::unit(8, "pt"),
        plot.margin = grid::unit(c(5, 5, 5, 5), "pt")
      )
  })

  volcano_plot_data <- reactive({
    req(input$matrix_type_volcano, input$group_by_volcano, input$volcano_group_1, input$volcano_group_2)
    validate(need(input$volcano_group_1 != input$volcano_group_2, "Choose two different groups to compare."))

    volcano_cells <- filtered_cell_tbl_volcano()
    group_values <- as.character(volcano_cells[[input$group_by_volcano]])
    group_2_label <- input$volcano_group_2
    group_2_values <- if (identical(group_2_label, "All others")) {
      unique(group_values[!is.na(group_values) & nzchar(group_values) & group_values != input$volcano_group_1])
    } else {
      group_2_label
    }
    keep <- !is.na(group_values) & nzchar(group_values) &
      (group_values == input$volcano_group_1 | group_values %in% group_2_values)
    dfp <- volcano_cells[keep, , drop = FALSE]
    group_values <- group_values[keep]

    validate(
      need(nrow(dfp) > 1, "Not enough cells available for this comparison."),
      need(sum(group_values == input$volcano_group_1) > 0, paste0("No cells found for ", input$volcano_group_1, ".")),
      need(sum(group_values %in% group_2_values) > 0, paste0("No cells found for ", group_2_label, "."))
    )

    mat <- mat_list[[input$matrix_type_volcano]]
    cell_idx <- match(dfp$cell, colnames(mat))
    valid_cells <- !is.na(cell_idx)
    dfp <- dfp[valid_cells, , drop = FALSE]
    group_values <- group_values[valid_cells]
    cell_idx <- cell_idx[valid_cells]
    validate(
      need(length(cell_idx) > 1, "Not enough selected cells are present in the selected matrix."),
      need(sum(group_values == input$volcano_group_1) > 0, paste0("No selected matrix cells found for ", input$volcano_group_1, ".")),
      need(sum(group_values %in% group_2_values) > 0, paste0("No selected matrix cells found for ", group_2_label, "."))
    )
    expr_mat <- mat[, cell_idx, drop = FALSE]
    feature_names <- rownames(mat)
    if (is.null(feature_names)) {
      feature_names <- paste0("idx:", seq_len(nrow(expr_mat)))
    }

    idx_1 <- which(group_values == input$volcano_group_1)
    idx_2 <- which(group_values %in% group_2_values)

    if (isTRUE(input$volcano_enable_memory_saving)) {
      max_cells_per_group <- input$volcano_max_cells_per_group %||% 2000
      if (isTRUE(max_cells_per_group > 0) && length(idx_1) > max_cells_per_group) {
        idx_1 <- sort(sample(idx_1, max_cells_per_group))
      }
      if (isTRUE(max_cells_per_group > 0) && length(idx_2) > max_cells_per_group) {
        idx_2 <- sort(sample(idx_2, max_cells_per_group))
      }

      cell_idx_1 <- match(dfp$cell[idx_1], colnames(mat))
      cell_idx_2 <- match(dfp$cell[idx_2], colnames(mat))
      mat_1 <- mat[, cell_idx_1, drop = FALSE]
      mat_2 <- mat[, cell_idx_2, drop = FALSE]

      mean_1 <- Matrix::rowMeans(mat_1, na.rm = TRUE)
      mean_2 <- Matrix::rowMeans(mat_2, na.rm = TRUE)
      mean_floor <- min(c(mean_1, mean_2), na.rm = TRUE)
      fc_offset <- if (is.finite(mean_floor) && mean_floor <= 0) abs(mean_floor) + 1e-6 else 1e-6
      log2_fc <- log2((mean_1 + fc_offset) / (mean_2 + fc_offset))
      log2_fc[!is.finite(log2_fc)] <- 0

      detect_1 <- Matrix::rowMeans(mat_1 > 0, na.rm = TRUE)
      detect_2 <- Matrix::rowMeans(mat_2 > 0, na.rm = TRUE)
      detect_keep <- pmax(detect_1, detect_2) >= (input$volcano_min_pct_diff %||% 0.02)
      fc_keep <- abs(log2_fc) >= (input$volcano_min_abs_log2_fc_prefilter %||% 0.1)
      keep_features <- detect_keep | fc_keep
      validate(need(sum(keep_features) > 0, "No features passed the memory-saving prefilter. Lower the thresholds and try again."))

      keep_idx <- which(keep_features)
      chunk_size <- max(100L, as.integer(input$volcano_test_chunk_size %||% 1000))
      p_values <- rep(1, length(keep_idx))

      for (chunk_start in seq(1L, length(keep_idx), by = chunk_size)) {
        chunk_end <- min(length(keep_idx), chunk_start + chunk_size - 1L)
        chunk_idx <- keep_idx[chunk_start:chunk_end]

        p_values[chunk_start:chunk_end] <- vapply(chunk_idx, function(i) {
          vals_1 <- as.numeric(mat_1[i, , drop = TRUE])
          vals_2 <- as.numeric(mat_2[i, , drop = TRUE])
          vals_1 <- vals_1[is.finite(vals_1)]
          vals_2 <- vals_2[is.finite(vals_2)]

          if (length(vals_1) == 0 || length(vals_2) == 0) {
            return(1)
          }
          if ((length(unique(vals_1)) < 2) && (length(unique(vals_2)) < 2) && identical(vals_1[1], vals_2[1])) {
            return(1)
          }

          tryCatch(
            stats::wilcox.test(vals_1, vals_2)$p.value,
            error = function(e) 1
          )
        }, numeric(1))
      }

      plot_df <- data.frame(
        feature = feature_names[keep_idx],
        mean_group_1 = mean_1[keep_idx],
        mean_group_2 = mean_2[keep_idx],
        detect_group_1 = detect_1[keep_idx],
        detect_group_2 = detect_2[keep_idx],
        log2_fc = log2_fc[keep_idx],
        p_value = p_values,
        stringsAsFactors = FALSE
      )
    } else {
      mean_1 <- Matrix::rowMeans(expr_mat[, idx_1, drop = FALSE], na.rm = TRUE)
      mean_2 <- Matrix::rowMeans(expr_mat[, idx_2, drop = FALSE], na.rm = TRUE)
      mean_floor <- min(c(mean_1, mean_2), na.rm = TRUE)
      fc_offset <- if (is.finite(mean_floor) && mean_floor <= 0) abs(mean_floor) + 1e-6 else 1e-6
      log2_fc <- log2((mean_1 + fc_offset) / (mean_2 + fc_offset))
      log2_fc[!is.finite(log2_fc)] <- 0

      p_values <- vapply(seq_len(nrow(expr_mat)), function(i) {
        vals_1 <- as.numeric(expr_mat[i, idx_1, drop = TRUE])
        vals_2 <- as.numeric(expr_mat[i, idx_2, drop = TRUE])
        vals_1 <- vals_1[is.finite(vals_1)]
        vals_2 <- vals_2[is.finite(vals_2)]

        if (length(vals_1) == 0 || length(vals_2) == 0) {
          return(1)
        }
        if ((length(unique(vals_1)) < 2) && (length(unique(vals_2)) < 2) && identical(vals_1[1], vals_2[1])) {
          return(1)
        }

        tryCatch(
          stats::wilcox.test(vals_1, vals_2)$p.value,
          error = function(e) 1
        )
      }, numeric(1))

      plot_df <- data.frame(
        feature = feature_names,
        mean_group_1 = mean_1,
        mean_group_2 = mean_2,
        log2_fc = log2_fc,
        p_value = p_values,
        stringsAsFactors = FALSE
      )
    }
    plot_df$padj <- p.adjust(plot_df$p_value, method = "BH")
    plot_df$neg_log10_padj <- -log10(pmax(plot_df$padj, 1e-300))
    plot_df$status <- "Not significant"
    plot_df$status[plot_df$log2_fc >= (input$volcano_fc_cutoff %||% 0.5) & plot_df$padj <= (input$volcano_fdr_cutoff %||% 0.05)] <- paste0("Higher in ", input$volcano_group_1)
    plot_df$status[plot_df$log2_fc <= -(input$volcano_fc_cutoff %||% 0.5) & plot_df$padj <= (input$volcano_fdr_cutoff %||% 0.05)] <- paste0("Higher in ", group_2_label)

    list(
      plot_df = plot_df,
      group_2_label = group_2_label
    )
  })

  volcano_plot_obj <- reactive({
    dat <- volcano_plot_data()
    plot_df <- dat$plot_df
    group_2_label <- dat$group_2_label
    fc_cutoff <- input$volcano_fc_cutoff %||% 0.5
    fdr_cutoff <- input$volcano_fdr_cutoff %||% 0.05
    y_cutoff <- -log10(fdr_cutoff)
    status_colors <- list(
      "Not significant" = "grey80",
      structure("#d62728", names = paste0("Higher in ", input$volcano_group_1)),
      structure("#2f7fe7", names = paste0("Higher in ", group_2_label))
    )
    x_limits <- range(plot_df$log2_fc, na.rm = TRUE)
    y_limits <- range(plot_df$neg_log10_padj, na.rm = TRUE)
    x_padding <- max(0.25, diff(x_limits) * 0.04)
    x_limits <- c(x_limits[1] - x_padding, x_limits[2] + x_padding)
    y_padding <- max(0.35, diff(y_limits) * 0.06)
    y_limits <- c(min(0, y_limits[1]) - 0.05, y_limits[2] + y_padding)

    plot_df$tooltip <- paste0(
      "<b>", plot_df$feature, "</b><br>",
      "Status: ", plot_df$status, "<br>",
      "log2FC: ", signif(plot_df$log2_fc, 4), "<br>",
      "-log10 adj p: ", signif(plot_df$neg_log10_padj, 4), "<br>",
      "adj p: ", signif(plot_df$padj, 4), "<br>",
      input$volcano_group_1, " mean: ", signif(plot_df$mean_group_1, 4), "<br>",
      group_2_label, " mean: ", signif(plot_df$mean_group_2, 4)
    )

    p <- ggplot(plot_df, aes(x = log2_fc, y = neg_log10_padj, color = status, text = tooltip)) +
      geom_point(size = 2.3, alpha = 0.9) +
      geom_vline(xintercept = c(-fc_cutoff, fc_cutoff), linetype = "dashed", color = "grey45", linewidth = 0.45) +
      geom_hline(yintercept = y_cutoff, linetype = "dashed", color = "grey45", linewidth = 0.45) +
      scale_color_manual(values = unlist(status_colors)) +
      coord_cartesian(xlim = x_limits, ylim = y_limits, clip = "off") +
      theme_classic(base_size = 18) +
      theme(
        plot.title = element_text(size = 20, face = "bold"),
        axis.title = element_text(size = 22, face = "bold"),
        axis.text = element_text(size = 16, color = "black"),
        legend.title = element_text(size = 18, face = "bold"),
        legend.text = element_text(size = 15),
        plot.margin = grid::unit(c(8, 40, 8, 40), "pt")
      ) +
      labs(
        x = paste0("log2 fold change (", input$volcano_group_1, " / ", group_2_label, ")"),
        y = "-log10 adjusted p-value",
        color = "Status"
      )

    p
  })

  volcano_plotly_obj <- reactive({
    gp <- volcano_plot_obj()
    plotly::ggplotly(gp, tooltip = "text") %>%
      plotly::layout(
        hoverlabel = list(align = "left"),
        legend = list(orientation = "h", x = 0, y = 1.08)
      )
  })

  motif_plot_data <- reactive({
    req(input$matrix_type_motif)
    req(input$group_by_motif)

    motifs_requested <- parse_motif_list(input$motif_list)
    validate(
      need(length(motifs_requested) > 0, "Enter at least one feature."),
      need(length(motifs_requested) <= 50, "Please enter no more than 50 features.")
    )

    mat <- mat_list[[input$matrix_type_motif]]
    motifs_available <- rownames(mat)
    motifs <- motifs_requested[motifs_requested %in% motifs_available]

    validate(need(length(motifs) > 0, paste0("None of the requested features were found in the ", input$matrix_type_motif, " matrix.")))

    dfp <- filtered_cell_tbl_motif()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))

    group_vals <- as.character(dfp[[input$group_by_motif]])
    keep <- !is.na(group_vals) & nzchar(group_vals)
    dfp <- dfp[keep, , drop = FALSE]
    group_vals <- group_vals[keep]

    validate(need(length(group_vals) > 0, "Selected grouping column has no non-missing values in the current subset."))

    cell_idx <- match(dfp$cell, colnames(mat))
    motif_idx <- match(motifs, rownames(mat))
    expr_mat <- as.matrix(mat[motif_idx, cell_idx, drop = FALSE])

    groups <- natural_sort_values(group_vals)
    groups <- apply_custom_order(groups, motif_group_order_state())
    avg_mat <- sapply(groups, function(g) {
      cols <- which(group_vals == g)
      rowMeans(expr_mat[, cols, drop = FALSE], na.rm = TRUE)
    })
    pct_mat <- sapply(groups, function(g) {
      cols <- which(group_vals == g)
      rowMeans(expr_mat[, cols, drop = FALSE] > 0, na.rm = TRUE) * 100
    })

    if (is.null(dim(avg_mat))) {
      avg_mat <- matrix(avg_mat, nrow = length(motifs), dimnames = list(motifs, groups))
    }
    if (is.null(dim(pct_mat))) {
      pct_mat <- matrix(pct_mat, nrow = length(motifs), dimnames = list(motifs, groups))
    }

    if (isTRUE(input$scale_motif_expr)) {
      avg_scaled <- t(scale(t(avg_mat)))
      avg_scaled[is.na(avg_scaled)] <- 0
    } else {
      avg_scaled <- avg_mat
    }

    row_order <- rownames(avg_scaled)
    col_order <- colnames(avg_scaled)

    cluster_motif_tree <- input$cluster_motif_tree %||% character(0)

    if ("row" %in% cluster_motif_tree && nrow(avg_scaled) > 1) {
      row_order <- rownames(avg_scaled)[hclust(dist(avg_scaled))$order]
    }
    if ("column" %in% cluster_motif_tree && ncol(avg_scaled) > 1) {
      col_order <- colnames(avg_scaled)[hclust(dist(t(avg_scaled)))$order]
    }

    plot_df <- expand.grid(
      motif = rownames(avg_scaled),
      group = colnames(avg_scaled),
      stringsAsFactors = FALSE
    )
    plot_df$avg_value <- as.vector(avg_scaled[cbind(match(plot_df$motif, rownames(avg_scaled)),
                                                    match(plot_df$group, colnames(avg_scaled)))])
    plot_df$pct_expr <- as.vector(pct_mat[cbind(match(plot_df$motif, rownames(pct_mat)),
                                                match(plot_df$group, colnames(pct_mat)))])
    plot_df$motif <- factor(plot_df$motif, levels = rev(row_order))
    plot_df$group <- factor(plot_df$group, levels = col_order)

    list(
      plot_df = plot_df,
      avg_scaled = avg_scaled,
      motifs_found = motifs,
      motifs_requested = motifs_requested
    )
  })

  selected_track_targets <- reactive({
    req(input$track_gene)
    genes <- unique(as.character(input$track_gene))
    genes <- genes[nzchar(genes)]
    req(length(genes) > 0)

    lapply(genes, function(gene_symbol) {
      base_region <- get_gene_region(gene_symbol)
      list(
        gene = gene_symbol,
        region = compact_region(
          base_region$chr,
          base_region$start - (input$track_extend_left %||% 0),
          base_region$end + (input$track_extend_right %||% 0)
        )
      )
    })
  })

  selected_track_region <- reactive({
    selected_track_targets()[[1]]$region
  })

  track_signal_data <- reactive({
    region <- selected_track_region()
    selected_tracks <- input$track_subset_values %||% as.character(track_info$track)
    validate(need(length(selected_tracks) > 0, "Select at least one cell type."))

    track_meta <- track_info[match(selected_tracks, track_info$track), , drop = FALSE]
    validate(need(nrow(track_meta) > 0, "No matching track metadata found."))

    track_meta <- track_meta[file.exists(track_meta$bw_path), , drop = FALSE]
    validate(need(nrow(track_meta) > 0, "No readable BigWig files were found for the selected cell types."))

    track_df <- lapply(seq_len(nrow(track_meta)), function(i) {
      sig <- summarise_bigwig_track(track_meta$bw_path[i], region, input$track_bins)
      sig$track <- track_meta$track[i]
      sig
    })
    track_df <- do.call(rbind, track_df)
    track_df$track <- factor(track_df$track, levels = rev(track_meta$track))
    track_df
  })

  track_peaks_data <- reactive({
    region <- selected_track_region()
    region_gr <- make_region_gr(region$chr, region$start, region$end)
    hits <- GenomicRanges::findOverlaps(peak_set, region_gr)
    if (length(hits) == 0) {
      return(data.frame(start = numeric(0), end = numeric(0)))
    }

    peaks <- peak_set[S4Vectors::queryHits(hits)]
    data.frame(
      start = GenomicRanges::start(peaks),
      end = GenomicRanges::end(peaks)
    )
  })

  track_genes_data <- reactive({
    region <- selected_track_region()
    genes_df_all <- gene_model_genes_df()
    gene_keep <- as.character(genes_df_all$seqnames) == region$chr &
      genes_df_all$end >= region$start &
      genes_df_all$start <= region$end
    genes <- genes_df_all[gene_keep, , drop = FALSE]

    if (nrow(genes) == 0) {
      return(list(genes = data.frame(), exons = data.frame()))
    }

    genes <- genes[order(genes$start, genes$end), , drop = FALSE]
    genes$lane <- assign_feature_lanes(genes)
    genes$is_target <- as.character(genes$symbol) %in% as.character(input$track_gene %||% character(0))
    genes$plot_start <- pmax(genes$start, region$start)
    genes$plot_end <- pmin(genes$end, region$end)
    label_pad <- max(500, round((region$end - region$start) * 0.05))
    genes$label_x <- pmax(region$start + label_pad, pmin((genes$start + genes$end) / 2, region$end - label_pad))

    exons_df_all <- gene_model_exons_df()
    exon_keep <- as.character(exons_df_all$seqnames) == region$chr &
      exons_df_all$end >= region$start &
      exons_df_all$start <= region$end &
      as.character(exons_df_all$symbol) %in% as.character(genes$symbol)
    exons <- exons_df_all[exon_keep, , drop = FALSE]

    if (nrow(exons) > 0) {
      exons$lane <- genes$lane[match(as.character(exons$symbol), as.character(genes$symbol))]
      exons$is_target <- genes$is_target[match(as.character(exons$symbol), as.character(genes$symbol))]
      exons$plot_start <- pmax(exons$start, region$start)
      exons$plot_end <- pmin(exons$end, region$end)
    }

    list(genes = genes, exons = exons)
  })

  track_links_data <- reactive({
    rbind(
      add_peak2gene_link_type(extract_peak2gene_links(selected_track_region())),
      extract_coaccessibility_links(selected_track_region())
    )
  })

  track_plot_obj <- reactive({
    selected_tracks <- input$track_subset_values %||% as.character(track_info$track)
    validate(need(length(selected_tracks) > 0, "Select at least one cell type."))

    track_meta <- track_info[match(selected_tracks, track_info$track), , drop = FALSE]
    validate(need(nrow(track_meta) > 0, "No matching track metadata found."))

    track_meta <- track_meta[file.exists(track_meta$bw_path), , drop = FALSE]
    validate(need(nrow(track_meta) > 0, "No readable BigWig files were found for the selected cell types."))

    base_text_size <- input$track_panel_title_size %||% 18
    track_name_size <- input$track_name_text_size %||% 18
    gene_text_size <- input$track_gene_text_size %||% 18
    show_axis <- input$track_show_axis %||% TRUE
    show_gene_panel <- input$track_show_gene_panel %||% TRUE
    show_peak_panel <- input$track_show_peak_panel %||% FALSE
    show_link_panel <- input$track_show_link_panel %||% FALSE

    track_targets <- selected_track_targets()
    multi_track_mode <- length(track_targets) > 1
    all_link_values <- unlist(lapply(track_targets, function(target) {
      links_df <- rbind(
        add_peak2gene_link_type(extract_peak2gene_links(target$region)),
        extract_coaccessibility_links(target$region)
      )
      if (!("value" %in% colnames(links_df))) {
        return(numeric(0))
      }
      as.numeric(links_df$value)
    }), use.names = FALSE)
    all_link_values <- all_link_values[is.finite(all_link_values)]
    global_link_limits <- if (length(all_link_values) > 0) range(all_link_values) else c(0, 1)
    if (!all(is.finite(global_link_limits)) || diff(global_link_limits) <= 0) {
      global_link_limits <- c(0, 1)
    }

    build_single_track_plot <- function(region, target_gene = NULL, show_left_labels = TRUE, show_link_legend = FALSE) {
      panel_base_text_size <- if (multi_track_mode) max(11, base_text_size - 2) else base_text_size
      panel_track_name_size <- if (multi_track_mode) max(10, track_name_size - 2) else track_name_size
      panel_gene_text_size <- if (multi_track_mode) max(10, gene_text_size - 2) else gene_text_size
      left_peak_margin <- if (show_left_labels) 34 else 2
      left_gene_margin <- if (show_left_labels) 84 else 2
      right_panel_margin <- if (show_link_legend) 10 else 2

      signal_df <- lapply(seq_len(nrow(track_meta)), function(i) {
        sig <- summarise_bigwig_track(track_meta$bw_path[i], region, input$track_bins)
        sig$track <- track_meta$track[i]
        sig
      })
      signal_df <- do.call(rbind, signal_df)
      signal_df$track <- factor(signal_df$track, levels = rev(track_meta$track))

      region_gr <- make_region_gr(region$chr, region$start, region$end)
      peak_hits <- GenomicRanges::findOverlaps(peak_set, region_gr)
      peaks_df <- if (length(peak_hits) == 0) {
        data.frame(start = numeric(0), end = numeric(0))
      } else {
        peaks <- peak_set[S4Vectors::queryHits(peak_hits)]
        data.frame(start = GenomicRanges::start(peaks), end = GenomicRanges::end(peaks))
      }

      genes_df_all <- gene_model_genes_df()
      gene_keep <- as.character(genes_df_all$seqnames) == region$chr &
        genes_df_all$end >= region$start &
        genes_df_all$start <= region$end
      genes_df <- genes_df_all[gene_keep, , drop = FALSE]
      exons_df <- data.frame()

      if (nrow(genes_df) > 0) {
        genes_df <- genes_df[order(genes_df$start, genes_df$end), , drop = FALSE]
        genes_df$lane <- assign_feature_lanes(genes_df)
        genes_df$is_target <- if (!is.null(target_gene)) {
          as.character(genes_df$symbol) == as.character(target_gene)
        } else {
          FALSE
        }
        genes_df$plot_start <- pmax(genes_df$start, region$start)
        genes_df$plot_end <- pmin(genes_df$end, region$end)
        label_pad <- max(500, round((region$end - region$start) * 0.05))
        genes_df$label_x <- pmax(region$start + label_pad, pmin((genes_df$start + genes_df$end) / 2, region$end - label_pad))

        exons_df_all <- gene_model_exons_df()
        exon_keep <- as.character(exons_df_all$seqnames) == region$chr &
          exons_df_all$end >= region$start &
          exons_df_all$start <= region$end &
          as.character(exons_df_all$symbol) %in% as.character(genes_df$symbol)
        exons_df <- exons_df_all[exon_keep, , drop = FALSE]

        if (nrow(exons_df) > 0) {
          exons_df$lane <- genes_df$lane[match(as.character(exons_df$symbol), as.character(genes_df$symbol))]
          exons_df$is_target <- genes_df$is_target[match(as.character(exons_df$symbol), as.character(genes_df$symbol))]
          exons_df$plot_start <- pmax(exons_df$start, region$start)
          exons_df$plot_end <- pmin(exons_df$end, region$end)
        }
      }

      links_df <- rbind(
        add_peak2gene_link_type(extract_peak2gene_links(region)),
        extract_coaccessibility_links(region)
      )
      links_curve_df <- build_peak2gene_curve_points(links_df, region)
      scale_info <- get_track_scalebar(region$end - region$start)
      scale_xend <- region$end - (region$end - region$start) * 0.03
      scale_xstart <- scale_xend - scale_info$width
      scale_y <- 0.12

      signal_plot <- ggplot(signal_df, aes(x = position, y = value, group = track)) +
        {
          if (isTRUE(input$track_fill_tracks)) {
            geom_area(aes(fill = track), alpha = 0.95, linewidth = 0.15, color = NA)
          } else {
            geom_line(aes(color = track), linewidth = 0.55)
          }
        } +
        {
          if (isTRUE(input$track_fill_tracks)) {
            scale_fill_manual(values = track_colors(), drop = FALSE)
          } else {
            scale_color_manual(values = track_colors(), drop = FALSE)
          }
        } +
        facet_grid(rows = vars(track), scales = "free_y", switch = "y") +
        coord_cartesian(xlim = c(region$start, region$end), expand = FALSE) +
        theme_classic(base_size = panel_base_text_size) +
        theme(
          panel.grid = element_blank(),
          panel.spacing.y = grid::unit(0, "lines"),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
          strip.background = element_rect(fill = "#d9d9d9", color = "black"),
          strip.text.y.left = if (show_left_labels) {
            element_text(angle = 0, size = panel_track_name_size, face = "plain")
          } else {
            element_blank()
          },
          axis.title.x = element_blank(),
          axis.text.x = if (isTRUE(show_axis)) element_text(size = panel_base_text_size - 1, color = "black") else element_blank(),
          axis.ticks.x = if (isTRUE(show_axis)) element_line(color = "black") else element_blank(),
          axis.line = element_blank(),
          axis.title.y = if (show_left_labels) element_text(size = panel_base_text_size, face = "bold") else element_blank(),
          axis.text.y = element_blank(),
          axis.ticks.y = element_blank(),
          legend.position = "none",
          legend.title = element_text(size = panel_base_text_size, face = "bold"),
          legend.text = element_text(size = max(12, panel_base_text_size - 1)),
          legend.key.height = grid::unit(0.55, "cm"),
          legend.key.width = grid::unit(0.4, "cm"),
          plot.title = element_text(size = panel_base_text_size, face = "bold"),
          strip.placement = "outside",
          plot.margin = grid::unit(c(2, right_panel_margin, 2, if (show_left_labels) 2 else 1), "pt")
        ) +
        labs(
          title = if (!is.null(target_gene)) target_gene else paste0(region$chr, ":", format(region$start, scientific = FALSE), "-", format(region$end, scientific = FALSE)),
          y = "(Norm. ATAC\nsignal)"
        )

      peaks_plot <- ggplot(peaks_df) +
        {
          if (nrow(peaks_df) > 0) {
            geom_rect(aes(xmin = start, xmax = end, ymin = 0.15, ymax = 0.85),
                      fill = "#d62728", color = "#d62728", linewidth = 0.2)
          }
        } +
        coord_cartesian(xlim = c(region$start, region$end), ylim = c(0, 1), expand = FALSE, clip = "off") +
        theme_classic(base_size = panel_base_text_size) +
        theme(
          axis.title = element_blank(),
          axis.text = element_blank(),
          axis.ticks = element_blank(),
          axis.line = element_blank(),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
          plot.margin = grid::unit(c(2, right_panel_margin, 2, left_peak_margin), "pt")
        )

      if (show_left_labels) {
        peaks_plot <- peaks_plot +
          annotate("text", x = region$start - (region$end - region$start) * 0.03, y = 0.5,
                   label = "Peaks", hjust = 1, size = panel_base_text_size / 3.2, fontface = "bold")
      }

      links_plot <- if (nrow(links_curve_df) > 0) {
        ggplot(links_curve_df, aes(x = x, y = y, group = group, color = value, linetype = type)) +
          geom_path(linewidth = 0.6, alpha = 0.85, lineend = "round") +
          scale_color_gradientn(colors = get_continuous_palette("coolwarm"), limits = global_link_limits, name = "Correlation") +
          scale_linetype_manual(values = c("Peak-to-gene" = "solid", "Co-accessibility" = "22"), name = "Link type") +
          coord_cartesian(xlim = c(region$start, region$end), ylim = c(0, 1.02), expand = FALSE, clip = "off") +
          theme_classic(base_size = panel_base_text_size) +
          theme(
            axis.title = element_blank(),
            axis.text = element_blank(),
            axis.ticks = element_blank(),
            axis.line = element_blank(),
            legend.position = if (show_link_legend) "right" else "none",
            legend.title = element_text(size = panel_base_text_size, face = "bold"),
            legend.text = element_text(size = max(12, panel_base_text_size - 1)),
            legend.key.height = grid::unit(0.6, "cm"),
            legend.key.width = grid::unit(0.4, "cm"),
            panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
            plot.margin = grid::unit(c(2, right_panel_margin, 2, left_peak_margin), "pt")
          ) +
          annotate("segment", x = scale_xstart, xend = scale_xend, y = scale_y, yend = scale_y,
                   linewidth = 0.5, color = "black") +
          annotate("segment", x = scale_xstart, xend = scale_xstart, y = scale_y - 0.035, yend = scale_y + 0.035,
                   linewidth = 0.5, color = "black") +
          annotate("segment", x = scale_xend, xend = scale_xend, y = scale_y - 0.035, yend = scale_y + 0.035,
                   linewidth = 0.5, color = "black") +
          annotate("text", x = (scale_xstart + scale_xend) / 2, y = scale_y + 0.055,
                   label = scale_info$label, size = panel_base_text_size / 3.8, color = "black")
      } else {
        ggplot() +
          coord_cartesian(xlim = c(region$start, region$end), ylim = c(0, 1), expand = FALSE, clip = "off") +
          theme_classic(base_size = panel_base_text_size) +
          theme(
            axis.title = element_blank(),
            axis.text = element_blank(),
            axis.ticks = element_blank(),
            axis.line = element_blank(),
            panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
            plot.margin = grid::unit(c(2, right_panel_margin, 2, left_peak_margin), "pt")
          ) +
          annotate("text", x = mean(c(region$start, region$end)), y = 0.55, label = "Links not available",
                   color = "grey45", size = panel_base_text_size / 3.6) +
          annotate("segment", x = scale_xstart, xend = scale_xend, y = scale_y, yend = scale_y,
                   linewidth = 0.5, color = "black") +
          annotate("segment", x = scale_xstart, xend = scale_xstart, y = scale_y - 0.035, yend = scale_y + 0.035,
                   linewidth = 0.5, color = "black") +
          annotate("segment", x = scale_xend, xend = scale_xend, y = scale_y - 0.035, yend = scale_y + 0.035,
                   linewidth = 0.5, color = "black") +
          annotate("text", x = (scale_xstart + scale_xend) / 2, y = scale_y + 0.055,
                   label = scale_info$label, size = panel_base_text_size / 3.8, color = "black")
      }

      if (show_left_labels) {
        links_plot <- links_plot +
          annotate("text", x = region$start - (region$end - region$start) * 0.03, y = 0.5,
                   label = "Links", hjust = 1, vjust = 0.5,
                   size = panel_base_text_size / 3.2, fontface = "bold")
      }

      genes_plot <- if (nrow(genes_df) > 0) {
        gene_label_x <- region$start - (region$end - region$start) * 0.035
        gene_label_y <- max(genes_df$lane, na.rm = TRUE) / 2 + 0.5

        ggplot(genes_df) +
          geom_segment(
            aes(x = plot_start, xend = plot_end, y = lane, yend = lane, color = is_target),
            linewidth = 1.45,
            lineend = "round",
            show.legend = FALSE
          ) +
          {
            if (nrow(exons_df) > 0) {
              geom_rect(
                data = exons_df,
                aes(
                  xmin = plot_start,
                  xmax = plot_end,
                  ymin = lane - 0.27,
                  ymax = lane + 0.27,
                  fill = is_target,
                  color = is_target
                ),
                inherit.aes = FALSE,
                linewidth = 0.35,
                show.legend = FALSE
              )
            }
          } +
          geom_label(aes(x = label_x, y = lane + 0.42, label = symbol, color = is_target),
                     fill = "white", linewidth = 0.3, size = panel_gene_text_size / 2.9,
                     label.padding = grid::unit(0.18, "lines"), show.legend = FALSE) +
          scale_color_manual(values = c("TRUE" = "#d62728", "FALSE" = "#2f7fe7"), guide = "none") +
          scale_fill_manual(values = c("TRUE" = "#d62728", "FALSE" = "#2f7fe7"), guide = "none") +
          coord_cartesian(xlim = c(region$start, region$end),
                          ylim = c(0.2, max(genes_df$lane, na.rm = TRUE) + 1.6),
                          expand = FALSE,
                          clip = "off") +
          theme_classic(base_size = panel_base_text_size) +
          theme(
            axis.title.y = element_blank(),
            axis.text.y = element_blank(),
            axis.ticks.y = element_blank(),
            axis.title.x = element_blank(),
            axis.text.x = if (isTRUE(show_axis)) element_text(size = panel_base_text_size - 1, color = "black") else element_blank(),
            axis.ticks.x = if (isTRUE(show_axis)) element_line(color = "black") else element_blank(),
            axis.line = element_blank(),
            legend.position = "none",
            panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
            plot.margin = grid::unit(c(2, right_panel_margin, 2, left_gene_margin), "pt")
          )
      } else {
        gene_label_x <- region$start - (region$end - region$start) * 0.035

        ggplot() +
          coord_cartesian(xlim = c(region$start, region$end), ylim = c(0, 1), expand = FALSE, clip = "off") +
          theme_classic(base_size = panel_base_text_size) +
          theme(
            axis.title.y = element_blank(),
            axis.text.y = element_blank(),
            axis.ticks.y = element_blank(),
            axis.title.x = element_blank(),
            axis.text.x = if (isTRUE(show_axis)) element_text(size = panel_base_text_size - 1, color = "black") else element_blank(),
            axis.ticks.x = if (isTRUE(show_axis)) element_line(color = "black") else element_blank(),
            axis.line = element_blank(),
            panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
            plot.margin = grid::unit(c(2, right_panel_margin, 2, left_gene_margin), "pt")
          ) +
          annotate("text", x = mean(c(region$start, region$end)), y = 0.55, label = "No genes in this window",
                   color = "grey45", size = panel_base_text_size / 3.6)
      }

      if (show_left_labels) {
        genes_plot <- genes_plot +
          annotate("text", x = gene_label_x, y = if (nrow(genes_df) > 0) gene_label_y else 0.92,
                   label = "Genes", hjust = 1, vjust = 0.5, size = panel_base_text_size / 3.1, fontface = "bold")
      }

      plot_list <- list(signal_plot)
      heights <- c(max(3.2, length(unique(signal_df$track)) * ((input$track_signal_height %||% 34) / 100)))

      if (isTRUE(show_peak_panel)) {
        plot_list <- c(plot_list, list(peaks_plot))
        heights <- c(heights, 0.7)
      }

      if (isTRUE(show_link_panel)) {
        plot_list <- c(plot_list, list(links_plot))
        heights <- c(heights, 1.0)
      }

      if (isTRUE(show_gene_panel)) {
        plot_list <- c(plot_list, list(genes_plot))
        heights <- c(heights, 1.4)
      }

      patchwork::wrap_plots(plotlist = plot_list, ncol = 1, heights = heights)
    }

    target_plots <- lapply(seq_along(track_targets), function(i) {
      target <- track_targets[[i]]
      build_single_track_plot(
        target$region,
        target$gene,
        show_left_labels = (i == 1),
        show_link_legend = isTRUE(show_link_panel) && i == length(track_targets)
      )
    })

    patchwork::wrap_plots(plotlist = target_plots, nrow = 1, guides = "collect") &
      theme(legend.position = "right")
  })

  output$track_region_summary <- renderUI({
    targets <- selected_track_targets()
    selected_tracks <- input$track_subset_values %||% as.character(track_info$track)
    missing_tracks <- selected_tracks[!file.exists(track_info$bw_path[match(selected_tracks, track_info$track)])]
    target_text <- paste0("Genes: ", paste(vapply(targets, `[[`, character(1), "gene"), collapse = ", "))

    tagList(
      tags$p(
        style = "margin-bottom: 10px; font-weight: 600;",
        target_text
      ),
      tags$div(
        lapply(targets, function(target) {
          tags$p(
            style = "margin-bottom: 6px;",
            paste0(
              target$gene, ": ",
              target$region$chr, ":",
              format(target$region$start, scientific = FALSE),
              "-",
              format(target$region$end, scientific = FALSE)
            )
          )
        })
      ),
      if (length(missing_tracks) > 0) {
        tags$p(
          style = "margin-top: -4px; margin-bottom: 10px; color: #8a5a00;",
          paste0("Skipped missing BigWig file for: ", paste(missing_tracks, collapse = ", "))
        )
      }
    )
  })

  output$track_plot_ui <- renderUI({
    plot_height <- applied_track_plot_height()
    plot_width <- paste0(applied_track_plot_width(), "px")

    plotOutput(
      "track_plot",
      height = paste0(plot_height, "px"),
      width = plot_width
    )
  })

  output$umap_cellinfo_ui <- renderUI({
    tagList(
      div(
        style = paste0("width:100%; max-width:", applied_cellfeature_plot_width(), "px;"),
        plotOutput("umap_cellinfo",
                   height = paste0(applied_cellfeature_plot_height(), "px"),
                   width = "100%")
      ),
      plotOutput("umap_cellinfo_legend", height = paste0(cellinfo_legend_height(), "px"), width = "100%")
    )
  })

  output$umap_feature_ui <- renderUI({
    tagList(
      div(
        style = paste0("width:100%; max-width:", applied_cellfeature_plot_width(), "px;"),
        plotOutput("umap_feature",
                   height = paste0(applied_cellfeature_plot_height(), "px"),
                   width = "100%")
      ),
      plotOutput("umap_feature_legend", height = paste0(feature_legend_height(), "px"), width = "100%")
    )
  })

  output$umap_cellinfo_1_ui <- renderUI({
    tagList(
      plotOutput("umap_cellinfo_1", height = paste0(applied_cellinfo_plot_height(), "px"), width = paste0(applied_cellinfo_plot_width(), "px")),
      plotOutput("umap_cellinfo_1_legend", height = paste0(cellinfo_1_legend_height(), "px"), width = paste0(applied_cellinfo_plot_width(), "px"))
    )
  })

  output$umap_cellinfo_2_ui <- renderUI({
    tagList(
      plotOutput("umap_cellinfo_2", height = paste0(applied_cellinfo_plot_height(), "px"), width = paste0(applied_cellinfo_plot_width(), "px")),
      plotOutput("umap_cellinfo_2_legend", height = paste0(cellinfo_2_legend_height(), "px"), width = paste0(applied_cellinfo_plot_width(), "px"))
    )
  })

  output$coexpression_plot_ui <- renderUI({
    plotOutput("coexpression_plot", height = paste0(applied_coexpr_plot_height(), "px"), width = paste0(applied_coexpr_plot_width(), "px"))
  })

  output$violin_plot_ui <- renderUI({
    plotOutput("violin_plot", height = paste0(applied_violin_plot_height(), "px"), width = paste0(applied_violin_plot_width(), "px"))
  })

  output$prop_plot_ui <- renderUI({
    plotOutput("prop_plot", height = paste0(applied_prop_plot_height(), "px"), width = paste0(applied_prop_plot_width(), "px"))
  })

  output$ridge_plot_ui <- renderUI({
    plotOutput("ridge_plot", height = paste0(applied_ridge_plot_height(), "px"), width = paste0(applied_ridge_plot_width(), "px"))
  })

  output$volcano_plot_ui <- renderUI({
    plotly::plotlyOutput("volcano_plot", height = paste0(applied_volcano_plot_height(), "px"), width = paste0(applied_volcano_plot_width(), "px"))
  })

  output$motif_summary_plot_ui <- renderUI({
    plotOutput("motif_summary_plot", height = paste0(applied_motif_plot_height(), "px"), width = paste0(applied_motif_plot_width(), "px"))
  })

  output$umap_cellinfo <- renderPlot({
    cellinfo_plot_display()
  })

  output$umap_cellinfo_legend <- renderPlot({
    cellinfo_legend_plot()
  })

  output$umap_feature <- renderPlot({
    feature_plot_display()
  })

  output$umap_feature_legend <- renderPlot({
    feature_legend_plot()
  })

  output$coexpression_plot <- renderPlot({
    coexpression_plot_obj()
  })

  output$violin_plot <- renderPlot({
    violin_plot_obj()
  })

  output$prop_plot <- renderPlot({
    proportion_plot_obj()
  })

  output$coexpression_legend <- renderPlot({
    coexpression_legend_plot_obj()
  })

  output$coexpression_summary_table <- renderTable({
    coexpression_summary_table_data()
  }, striped = TRUE, bordered = FALSE, spacing = "s", rownames = FALSE)

  cellinfo_plot_1_full <- reactive({
    req(input$color_by_1)
    dfp <- filtered_cell_tbl_cellinfo_1()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))
    make_cellinfo_plot(dfp, "umap1", "umap2", input$color_by_1, input$pt_size_cellinfo %||% 0.6, input$cellinfo_font_size %||% 18, input$cellinfo_label_clusters %||% FALSE, input$cellinfo_pair_palette_1 %||% "Original",
                       input$highlight_by_cellinfo, input$highlight_values_cellinfo, cellinfo_custom_colors_1(),
                       legend_position = "top", legend_direction = "horizontal",
                       legend_text_size = input$cellinfo_legend_text_size %||% 15)
  })

  cellinfo_plot_1_display <- reactive({
    cellinfo_plot_1_full() + theme(legend.position = "none")
  })

  cellinfo_legend_plot_1 <- reactive({
    legend <- cowplot::get_legend(cellinfo_plot_1_full())
    cowplot::ggdraw(legend)
  })

  cellinfo_1_legend_height <- reactive({
    req(input$color_by_1)
    dfp <- filtered_cell_tbl_cellinfo_1()
    n_groups <- length(unique(as.character(dfp[[input$color_by_1]])))
    legend_rows <- max(1L, ceiling(n_groups / 4))
    legend_text_size <- input$cellinfo_legend_text_size %||% 15
    26 + (legend_rows * (legend_text_size + 18))
  })

  output$umap_cellinfo_1 <- renderPlot({
    cellinfo_plot_1_display()
  })

  output$umap_cellinfo_1_legend <- renderPlot({
    cellinfo_legend_plot_1()
  })

  cellinfo_plot_2_full <- reactive({
    req(input$color_by_2)
    dfp <- filtered_cell_tbl_cellinfo_2()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))
    make_cellinfo_plot(dfp, "umap1", "umap2", input$color_by_2, input$pt_size_cellinfo %||% 0.6, input$cellinfo_font_size %||% 18, input$cellinfo_label_clusters %||% FALSE, input$cellinfo_pair_palette_2 %||% "Original",
                       input$highlight_by_cellinfo, input$highlight_values_cellinfo, cellinfo_custom_colors_2(),
                       legend_position = "top", legend_direction = "horizontal",
                       legend_text_size = input$cellinfo_legend_text_size %||% 15)
  })

  cellinfo_plot_2_display <- reactive({
    cellinfo_plot_2_full() + theme(legend.position = "none")
  })

  cellinfo_legend_plot_2 <- reactive({
    legend <- cowplot::get_legend(cellinfo_plot_2_full())
    cowplot::ggdraw(legend)
  })

  cellinfo_2_legend_height <- reactive({
    req(input$color_by_2)
    dfp <- filtered_cell_tbl_cellinfo_2()
    n_groups <- length(unique(as.character(dfp[[input$color_by_2]])))
    legend_rows <- max(1L, ceiling(n_groups / 4))
    legend_text_size <- input$cellinfo_legend_text_size %||% 15
    26 + (legend_rows * (legend_text_size + 18))
  })

  output$umap_cellinfo_2 <- renderPlot({
    cellinfo_plot_2_display()
  })

  output$umap_cellinfo_2_legend <- renderPlot({
    cellinfo_legend_plot_2()
  })

  motif_summary_plot_obj <- reactive({
    dat <- motif_plot_data()
    plot_df <- dat$plot_df
    avg_scaled <- dat$avg_scaled
    motif_palette <- get_continuous_palette(input$motif_palette)
    fs <- get_plot_font_sizes(18)

    x_var <- if (isTRUE(input$swap_motif_axes)) "motif" else "group"
    y_var <- if (isTRUE(input$swap_motif_axes)) "group" else "motif"

    if (identical(input$motif_plot_type, "heatmap")) {
      display_mat <- if (isTRUE(input$swap_motif_axes)) t(avg_scaled) else avg_scaled
      cluster_motif_tree <- input$cluster_motif_tree %||% character(0)
      show_row_tree <- "row" %in% cluster_motif_tree && nrow(display_mat) > 1
      show_col_tree <- "column" %in% cluster_motif_tree && ncol(display_mat) > 1

      row_hclust <- if (show_row_tree) stats::hclust(stats::dist(display_mat)) else NULL
      col_hclust <- if (show_col_tree) stats::hclust(stats::dist(t(display_mat))) else NULL

      if (!is.null(row_hclust)) {
        display_mat <- display_mat[row_hclust$order, , drop = FALSE]
      }
      if (!is.null(col_hclust)) {
        display_mat <- display_mat[, col_hclust$order, drop = FALSE]
      }

      heatmap_df <- expand.grid(
        row_index = seq_len(nrow(display_mat)),
        col_index = seq_len(ncol(display_mat)),
        stringsAsFactors = FALSE
      )
      heatmap_df$avg_value <- as.vector(display_mat[cbind(heatmap_df$row_index, heatmap_df$col_index)])
      heatmap_df$plot_y <- nrow(display_mat) - heatmap_df$row_index + 1

      heatmap_plot_base <- ggplot(heatmap_df, aes(x = col_index, y = plot_y, fill = avg_value)) +
        geom_tile(width = 1, height = 1) +
        scale_x_continuous(
          breaks = seq_len(ncol(display_mat)),
          labels = colnames(display_mat),
          limits = c(0.5, ncol(display_mat) + 0.5),
          expand = c(0, 0)
        ) +
        scale_y_continuous(
          breaks = rev(seq_len(nrow(display_mat))),
          labels = rownames(display_mat),
          limits = c(0.5, nrow(display_mat) + 0.5),
          expand = c(0, 0)
        ) +
        scale_fill_gradientn(colors = motif_palette) +
        theme_classic(base_size = fs$base) +
        theme(
          axis.title = element_blank(),
          axis.text.x = element_text(size = fs$text, angle = 45, hjust = 1, color = "black"),
          axis.text.y = element_text(size = fs$text + 1, color = "black"),
          axis.ticks.length = grid::unit(0.15, "cm"),
          legend.title = element_text(size = fs$legend_title, face = "bold"),
          legend.text = element_text(size = fs$legend_text),
          legend.key.height = grid::unit(1.1, "cm"),
          legend.key.width = grid::unit(0.5, "cm"),
          plot.margin = grid::unit(c(5.5, 0, 5.5, 5.5), "pt")
        ) +
        labs(fill = if (isTRUE(input$scale_motif_expr)) "Scaled\nsignal" else "Average\nsignal")

      heatmap_legend <- cowplot::get_legend(heatmap_plot_base + theme(legend.position = "right"))
      legend_plot <- cowplot::ggdraw(heatmap_legend)
      heatmap_plot <- heatmap_plot_base + theme(legend.position = "none")

      row_tree_plot <- if (!is.null(row_hclust)) {
        row_segments <- ggdendro::segment(ggdendro::dendro_data(as.dendrogram(row_hclust)))
        ggplot(
          row_segments,
          aes(
            x = y,
            y = nrow(display_mat) - x + 1,
            xend = yend,
            yend = nrow(display_mat) - xend + 1
          )
          ) +
          geom_segment(linewidth = 0.4, color = "black") +
          scale_x_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.06))) +
          scale_y_continuous(
            limits = c(0.5, nrow(display_mat) + 0.5),
            expand = c(0, 0)
          ) +
          theme_void() +
          theme(plot.margin = grid::unit(c(5.5, 5.5, 5.5, 4), "pt"))
      } else {
        NULL
      }

      col_tree_plot <- if (!is.null(col_hclust)) {
        col_segments <- ggdendro::segment(ggdendro::dendro_data(as.dendrogram(col_hclust)))
        ggplot(col_segments, aes(x = x, y = y, xend = xend, yend = yend)) +
          geom_segment(linewidth = 0.4, color = "black") +
          scale_x_continuous(
            limits = c(0.5, ncol(display_mat) + 0.5),
            expand = c(0, 0)
          ) +
          scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.06))) +
          theme_void() +
          theme(plot.margin = grid::unit(c(5.5, 0, 0, 5.5), "pt"))
      } else {
        NULL
      }

      if (!is.null(row_tree_plot) && !is.null(col_tree_plot)) {
        top_row <- col_tree_plot + patchwork::plot_spacer() + patchwork::plot_spacer() +
          patchwork::plot_layout(widths = c(1, 0.16, 0.18))
        bottom_row <- heatmap_plot + row_tree_plot + legend_plot +
          patchwork::plot_layout(widths = c(1, 0.16, 0.18))
        return((top_row / bottom_row) + patchwork::plot_layout(heights = c(0.18, 1)))
      }

      if (!is.null(col_tree_plot)) {
        top_row <- col_tree_plot + patchwork::plot_spacer() +
          patchwork::plot_layout(widths = c(1, 0.18))
        bottom_row <- heatmap_plot + legend_plot +
          patchwork::plot_layout(widths = c(1, 0.18))
        return((top_row / bottom_row) + patchwork::plot_layout(heights = c(0.18, 1)))
      }

      if (!is.null(row_tree_plot)) {
        return((heatmap_plot + row_tree_plot + legend_plot) + patchwork::plot_layout(widths = c(1, 0.16, 0.18)))
      }

      return((heatmap_plot + legend_plot) + patchwork::plot_layout(widths = c(1, 0.18)))
    } else {
      p <- ggplot(plot_df, aes(x = .data[[x_var]], y = .data[[y_var]])) +
        geom_point(aes(size = pct_expr, color = avg_value), alpha = 0.95) +
        scale_size(range = c(2.2, max(6, input$motif_point_max)), limits = c(0, 100)) +
        scale_color_gradientn(colors = motif_palette)
      return(
        p +
          theme_classic(base_size = fs$base) +
          theme(
            axis.title = element_blank(),
            axis.text.x = element_text(size = fs$text, angle = 45, hjust = 1, color = "black"),
            axis.text.y = element_text(size = fs$text + 1, color = "black"),
            legend.title = element_text(size = fs$legend_title, face = "bold"),
            legend.text = element_text(size = fs$legend_text)
          ) +
          labs(
            color = if (isTRUE(input$scale_motif_expr)) "Scaled\nsignal" else "Average\nsignal",
            size = "% cells"
          )
      )
    }
  })

  output$motif_summary_plot <- renderPlot({
    motif_summary_plot_obj()
  })

  output$ridge_plot <- renderPlot({
    ridge_plot_obj()
  })

  output$volcano_plot <- plotly::renderPlotly({
    volcano_plotly_obj()
  })

  output$track_plot <- renderPlot({
    validate(
      need(length(input$track_subset_values %||% as.character(track_info$track)) > 0, "Select at least one cell type."),
      need((input$track_bins %||% 0) >= 100, "Signal bins must be at least 100.")
    )
    track_plot_obj()
  })

  cellinfo_plot_1 <- reactive({
    req(input$color_by_1)
    dfp <- filtered_cell_tbl_cellinfo_1()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))
    make_cellinfo_plot(dfp, "umap1", "umap2", input$color_by_1, input$pt_size_cellinfo %||% 0.6, input$cellinfo_font_size %||% 18, input$cellinfo_label_clusters %||% FALSE, input$cellinfo_pair_palette_1 %||% "Original",
                       input$highlight_by_cellinfo, input$highlight_values_cellinfo, cellinfo_custom_colors_1(),
                       legend_position = "top", legend_direction = "horizontal")
  })

  cellinfo_plot_2 <- reactive({
    req(input$color_by_2)
    dfp <- filtered_cell_tbl_cellinfo_2()
    validate(need(nrow(dfp) > 0, "No cells selected. Choose at least one group to display."))
    make_cellinfo_plot(dfp, "umap1", "umap2", input$color_by_2, input$pt_size_cellinfo %||% 0.6, input$cellinfo_font_size %||% 18, input$cellinfo_label_clusters %||% FALSE, input$cellinfo_pair_palette_2 %||% "Original",
                       input$highlight_by_cellinfo, input$highlight_values_cellinfo, cellinfo_custom_colors_2(),
                       legend_position = "top", legend_direction = "horizontal")
  })

  output$download_cellinfo_1 <- downloadHandler(
    filename = function() paste0("UMAP_CellInfo_1_", input$color_by_1, ".", input$dl_format_cellinfo),
    content = function(file) {
      fmt <- input$dl_format_cellinfo
      tmp <- save_plot_file(cellinfo_plot_1(), paste0("UMAP_CellInfo_1_", input$color_by_1),
                            fmt, input$dl_width_cellinfo, input$dl_height_cellinfo, input$dl_dpi_cellinfo)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_cellinfo_2 <- downloadHandler(
    filename = function() paste0("UMAP_CellInfo_2_", input$color_by_2, ".", input$dl_format_cellinfo),
    content = function(file) {
      fmt <- input$dl_format_cellinfo
      tmp <- save_plot_file(cellinfo_plot_2(), paste0("UMAP_CellInfo_2_", input$color_by_2),
                            fmt, input$dl_width_cellinfo, input$dl_height_cellinfo, input$dl_dpi_cellinfo)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_cellinfo <- downloadHandler(
    filename = function() paste0("UMAP_CellInfo.", input$dl_format),
    content = function(file) {
      fmt <- input$dl_format
      tmp <- save_plot_file(cellinfo_plot(), "UMAP_CellInfo",
                            fmt, input$dl_width, input$dl_height, input$dl_dpi)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_feature <- downloadHandler(
    filename = function() paste0("UMAP_FeatureExpr_", input$matrix_type, ".", input$dl_format),
    content = function(file) {
      fmt <- input$dl_format
      tmp <- save_plot_file(feature_plot(), paste0("UMAP_FeatureExpr_", input$matrix_type),
                            fmt, input$dl_width, input$dl_height, input$dl_dpi)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_coexpression_plot <- downloadHandler(
    filename = function() paste0("Coexpression_", input$matrix_type_coexpr, ".", input$dl_format_coexpr),
    content = function(file) {
      fmt <- input$dl_format_coexpr
      tmp <- save_plot_file(coexpression_plot_obj(), paste0("Coexpression_", input$matrix_type_coexpr),
                            fmt, input$dl_width_coexpr, input$dl_height_coexpr, input$dl_dpi_coexpr)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_violin_plot <- downloadHandler(
    filename = function() paste0("Violin_Boxplot_", input$violin_x_by, ".", input$dl_format_violin),
    content = function(file) {
      fmt <- input$dl_format_violin
      tmp <- save_plot_file(violin_plot_obj(), paste0("Violin_Boxplot_", input$violin_x_by),
                            fmt, input$dl_width_violin, input$dl_height_violin, input$dl_dpi_violin)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_prop_plot <- downloadHandler(
    filename = function() paste0("Proportion_", input$prop_x_by, "_by_", input$prop_fill_by, ".", input$dl_format_prop),
    content = function(file) {
      fmt <- input$dl_format_prop
      tmp <- save_plot_file(proportion_plot_obj(), paste0("Proportion_", input$prop_x_by, "_by_", input$prop_fill_by),
                            fmt, input$dl_width_prop, input$dl_height_prop, input$dl_dpi_prop)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_ridge_plot <- downloadHandler(
    filename = function() paste0("Ridgeplot_Motif.", input$dl_format_ridge),
    content = function(file) {
      fmt <- input$dl_format_ridge
      tmp <- save_plot_file(ridge_plot_obj(), "Ridgeplot_Motif",
                            fmt, input$dl_width_ridge, input$dl_height_ridge, input$dl_dpi_ridge)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_volcano_plot <- downloadHandler(
    filename = function() paste0("Volcano_", input$matrix_type_volcano, "_", input$volcano_group_1, "_vs_", input$volcano_group_2, ".", input$dl_format_volcano),
    content = function(file) {
      fmt <- input$dl_format_volcano
      tmp <- save_plot_file(volcano_plot_obj(), paste0("Volcano_", input$matrix_type_volcano, "_", input$volcano_group_1, "_vs_", input$volcano_group_2),
                            fmt, input$dl_width_volcano, input$dl_height_volcano, input$dl_dpi_volcano)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_motif_summary <- downloadHandler(
    filename = function() paste0(input$matrix_type_motif, "_Summary_", input$motif_plot_type, ".", input$dl_format_motif),
    content = function(file) {
      fmt <- input$dl_format_motif
      tmp <- save_plot_file(motif_summary_plot_obj(), paste0(input$matrix_type_motif, "_Summary_", input$motif_plot_type),
                            fmt, input$dl_width_motif, input$dl_height_motif, input$dl_dpi_motif)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$download_track_plot <- downloadHandler(
    filename = function() {
      genes <- unique(as.character(input$track_gene %||% character(0)))
      if (length(genes) == 1) {
        paste0("Trackplot_", genes, ".", input$dl_format_track)
      } else {
        paste0("Trackplot_", length(genes), "_genes.", input$dl_format_track)
      }
    },
    content = function(file) {
      fmt <- input$dl_format_track
      genes <- unique(as.character(input$track_gene %||% character(0)))
      filename_base <- if (length(genes) == 1) {
        paste0("Trackplot_", genes)
      } else {
        paste0("Trackplot_", length(genes), "_genes")
      }
      tmp <- save_plot_file(track_plot_obj(), filename_base,
                            fmt, input$dl_width_track, input$dl_height_track, input$dl_dpi_track)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )
}

# -----------------------------
# 7) Run app
# -----------------------------
