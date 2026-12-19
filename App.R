
library(shiny)


source('./MUNANA2.R')
source('./report.R')
source('./utilities.R')


######## EXAMPLE DATA SETS ########

# Example data shipped with the app (relative to the app folder).
# 'files' maps a data slot to the file name shown on download.
example_sets <- list(
    '7_10_11' = list(label = 'PR8 + NPR-07/10/11', type = 'kinetic',
                     dir = './Sample Data Sets/PR8 virus + MAbs NPR-07 -10 -11',
                     files = c(std  = 'standard_table.xlsx',
                               smpl = 'sample_table.xlsx',
                               rfu  = 'RFU Data.xlsx')),
    '5_7_11'  = list(label = 'PR8 + NPR-05/07/11', type = 'kinetic',
                     dir = './Sample Data Sets/PR8 virus + MAbs NPR-05 -07 -11',
                     files = c(std  = 'standard_table.xlsx',
                               smpl = 'sample_table.xlsx',
                               rfu  = 'RFU Data.xlsx')),
    'br_diff' = list(label = 'Brightness Difference', type = 'br_diff',
                     dir = './Sample Data Sets/4-MU vs MUNANA brightness difference',
                     files = c(br = '4-MU vs MUNANA.xlsx')),
    'spectra' = list(label = '4-MU & MUNANA spectra', type = 'spectra',
                     dir = './Sample Data Sets/4-MU and MUNANA spectra',
                     files = c(spectrum = '4-MU and MUNANA spectra.xlsx'))
)

kinetic_examples <- c('PR8 + NPR-07/10/11' = '7_10_11',
                      'PR8 + NPR-05/07/11' = '5_7_11')


######## SUPPLEMENTARY FUNCTIONS ########

init_result_table <- function(samples) {
    len <- length(samples)
    data.frame(name = samples,
               Vmax = numeric(len),
               Vmax_lower = numeric(len),
               Vmax_upper = numeric(len),
               Km = numeric(len),
               Km_lower = numeric(len),
               Km_upper = numeric(len))
}


edit_result_table <- function(df, name,
                              Vmax, Vmax_lower, Vmax_upper,
                              Km, Km_lower, Km_upper) {
    df$Vmax[df$name == name] <- Vmax
    df$Vmax_lower[df$name == name] <- Vmax_lower
    df$Vmax_upper[df$name == name] <- Vmax_upper
    df$Km[df$name == name] <- Km
    df$Km_lower[df$name == name] <- Km_lower
    df$Km_upper[df$name == name] <- Km_upper
    df
}


get_coef_ci <- function(model, par) {
    coefs <- coef(model)
    ci <- confint(model)
    switch(par,
           'Vmax' = signif(c(coefs[1], ci[1,1], ci[1,2]), 4),
           'Km' = signif(c(coefs[2], ci[2,1], ci[2,2]), 4),
           NULL)
}


######## SHINY APPLICATION ########


ui <- fluidPage(title = 'Kinetic MUNANA App',
    
    titlePanel(title = h1('Kinetic MUNANA App', align = 'center')),
    
    navbarPage('Steps:', id = 'main_tabs',
               
               tabPanel('Loading files',
                        
                        sidebarLayout(
                            sidebarPanel(
                                
                                h4('Example Data'),
                                selectInput('example_kinetic', label = NULL, choices = kinetic_examples),
                                actionButton('load_example_kinetic', 'Load example', icon = icon('upload')),
                                helpText('Loads all three tables at once. Then go to the Standard tab and press Calculate.'),
                                hr(),
                                
                                h4('Standard Table'),
                                fluidRow(
                                    column(width = 5,
                                           numericInput('st_table_from', 'From:', value = 1, min = 1, max = 12)),
                                    column(width = 5,
                                           numericInput('st_table_to', 'To:', value = 2, min = 1, max = 12))
                                ),
                                downloadButton('save_st_table', 'Save Template', icon = icon('file-excel')),
                                br(), br(),
                                fileInput('st_table_file', label = 'Choose file:', accept = c('.csv', '.xlsx')),
                                
                                h4('Sample Table'),
                                fluidRow(
                                    column(width = 5,
                                           numericInput('sample_table_from', 'From:', value = 3, min = 1, max = 12)),
                                    column(width = 5,
                                           numericInput('sample_table_to', 'To:', value = 3, min = 1, max = 12))),
                                downloadButton('save_sample_table', 'Save Template', icon = icon('file-excel')),
                                br(), br(),
                                fileInput('sample_table_file', label = 'Choose file:', accept = c('.csv', '.xlsx')),
                                
                                h4('RFU Data'),
                                downloadButton('save_RFU_table', 'Save Template', icon = icon('file-excel')), br(), br(),
                                selectInput('time_format', label = 'Time format',
                                            choices = c('Excel' = 'excel', 'Seconds' = 'sec',
                                                        'Minutes' = 'min', 'Hours' = 'hour'),
                                            selected = 'Excel'),
                                fileInput('RFU_table_file', label = 'Choose file:', accept = c('.csv', '.xlsx')),
                                
                                width = 2),
                            
                            
                            mainPanel(
                                
                                fluidRow(
                                    column(6,
                                           wellPanel(
                                               h3('Standard Table'),
                                               textOutput('std_source'),
                                               tableOutput('standard_table'))),
                                    column(6,
                                           wellPanel(
                                               h3('Sample Table'),
                                               textOutput('smpl_source'),
                                               tableOutput('sample_table')))
                                ),
                                wellPanel(
                                    h3('RFU Data'),
                                    textOutput('rfu_source'),
                                    tableOutput('RFU_table')
                                )
                            )
                        )
               ),
               
               tabPanel('Standard',
                        
                        sidebarLayout(
                            sidebarPanel(
                                selectInput('calib_method', 'Calibration Method:',
                                            choices = c('Log-linear' = 'log-linear',
                                                        'Linear' = 'linear')),
                                checkboxInput('bright_check', 'Brightness Correction', value = FALSE),
                                conditionalPanel(condition = 'input.bright_check == true',
                                                 numericInput('bright', 'Brightness Difference',
                                                              value = 250, min = 50, max = 1000)),
                                actionButton('calculate', 'Calculate'),
                                width = 2),
                            
                            mainPanel(
                                wellPanel(h3('Standard plot'),
                                          plotOutput('standard_plot', width =  "650px", height = "500px"), br(),
                                          selectInput('standard_plot_mode', label = 'Mode',
                                                      choices = c('Averaged' = 'averaged', 'Individual' = 'individual'),
                                                      selected = 'Averaged', width = '650px')
                                ),
                                wellPanel(h3('Parameters of calibration curves'),
                                          fluidRow(
                                              column(3,
                                                     plotOutput('plot_intercept', width = "300px", height = "270px"),
                                                     checkboxInput('int_edit_check', 'Change Y axis limits', value = FALSE),
                                                     conditionalPanel(condition = 'input.int_edit_check == true',
                                                                      fluidRow(
                                                                          column(4,
                                                                                 numericInput('int_y_min', 'Min',
                                                                                              value = -7, min = -15, max = 15, step = 0.1)),
                                                                          column(4,
                                                                                 numericInput('int_y_max', 'Max',
                                                                                              value = -5, min = -15, max = 15, step = 0.1)
                                                                          )
                                                                      )
                                                     )
                                              ),
                                              column(3, offset = 1,
                                                     plotOutput('plot_slope', width = "300px", height = "270px"),
                                                     checkboxInput('slope_edit_check', 'Change Y axis limits', value = FALSE),
                                                     conditionalPanel(condition = 'input.slope_edit_check == true',
                                                                      fluidRow(
                                                                          column(4,
                                                                                 numericInput('slope_y_min', 'Min',
                                                                                              value = 0.5, min = 0, max = 2, step = 0.1)),
                                                                          column(4,
                                                                                 numericInput('slope_y_max', 'Max',
                                                                                              value = 1.5, min = 1, max = 2, step = 0.1)
                                                                          )
                                                                      )
                                                     )
                                              ),
                                              column(3, offset = 1,
                                                     plotOutput('plot_Rsq', width = "300px", height = "270px"),
                                                     checkboxInput('rsq_edit_check', 'Change Y axis limits', value = FALSE),
                                                     conditionalPanel(condition = 'input.rsq_edit_check == true',
                                                                      fluidRow(
                                                                          column(4,
                                                                                 numericInput('rsq_y_min', 'Min',
                                                                                              value = 0.99, min = 0.5, max = 0.99, step = 0.01)),
                                                                          column(4,
                                                                                 numericInput('rsq_y_max', 'Max',
                                                                                              value = 1.01, min = 1.0, max = 1.2, step = 0.01)
                                                                          )
                                                                      )
                                                     )
                                              )
                                          )
                                )
                            )
                        )
                        
               ),
               
               tabPanel('Progress curves',
                        
                        sidebarLayout(
                            sidebarPanel(
                                selectInput('prog_curve_mode', label = 'Mode',
                                            choices = c('All in one' = 'all',
                                                        'By sample' = 'by sample',
                                                        'By sample & concentration' = 'by sample & conc'),
                                            selected = 'by sample'),
                                checkboxInput('add_velo', 'Show velocities', value = TRUE),
                                width = 2),
                            
                            mainPanel(
                                wellPanel(
                                    uiOutput('plot_progress_curves', width = "2000px", height = "900px")
                                )
                            )
                        )
               ),
               
               tabPanel('Michaelis-Menten Models',
                        
                        sidebarLayout(
                            sidebarPanel(
                                h4('Non-linear model parameters'),
                                uiOutput('sample_list'),
                                checkboxInput('manual_vmax_km', 'Manual guess of Vmax and Km', value = FALSE),
                                conditionalPanel(condition = 'input.manual_vmax_km == true',
                                                 fluidRow(
                                                   column(width = 5,
                                                          numericInput('Vmax', label = 'Vmax', value = 0.15, min = 0.01, max = 200, step = 0.01)
                                                   ),
                                                   column(width = 5,
                                                          numericInput('Km', label = 'Km', value = 35, min = 1, max = 2000, step = 1)
                                                   )
                                                 )
                                ),
                                width = 2),
                            
                            mainPanel(
                                wellPanel(
                                    h3('Velocity Data'),
                                    fluidRow(column(7,
                                                    tableOutput('velo_table_output')),
                                             column(4,
                                                    downloadButton('save_current_velocity_table', 'Save Current Data', icon = icon('file-excel')),
                                                    br(), br(),
                                                    downloadButton('save_all_velocity_table', 'Save All Data', icon = icon('file-excel'))
                                                    ))
                                ),
                                wellPanel(
                                    h3('Michaelis-Menten Plot'),
                                    fluidRow(
                                        column(7,
                                               plotOutput('mm_plot', width = "600px", height = "500px"),
                                               checkboxInput('add_mm_line', 'Show model', value = TRUE)
                                        ),
                                        column(4,
                                               htmlOutput('nls_model_text'),
                                               br(),
                                               verbatimTextOutput('Vmax_out'),
                                               verbatimTextOutput('Km_out'),
                                               tags$head(tags$style(HTML('#nls_model_text
                                                                         {font-family: "Courier New"}'))
                                               ),
                                               tags$head(tags$style(HTML('#Vmax_out
                                                                         {font-size: 20px;
                                                                          font-family: "Courier New";
                                                                          color: red}'))
                                               ),
                                               tags$head(tags$style(HTML('#Km_out
                                                                         {font-size: 20px;
                                                                          font-family: "Courier New";
                                                                          color: red}'))
                                               ),
                                               h4('95% confidence intervals are shown in parentheses')
                                        )
                                    )
                                ),
                                wellPanel(
                                    h3('Result Table'),
                                    fluidRow(
                                        column(7,
                                               tableOutput('result_table')),
                                        column(4,
                                               downloadButton('save_mm_table', 'Save Data', icon = icon('file-excel')))
                                    )
                                )
                            )
                        )
               ),
               
               tabPanel('Plots',
                        
                        sidebarLayout(
                            sidebarPanel(
                                h4('Samples'), br(),
                                uiOutput('sample_check_list'),
                            width = 2),
                            mainPanel(
                                wellPanel(
                                    h3('Michaelis-Menten Plots'), br(),
                                    fluidRow(
                                        column(9,
                                               plotOutput('mm_plots_layout', width = "850px", height = "750px")),
                                        column(2,
                                               tableOutput('result_table_selected'))
                                    )
                                ),
                                wellPanel(
                                    h3('Km vs Vmax Plot'), br(),
                                    plotOutput('km_vmax_plot', width = "850px", height = "750px"),
                                    checkboxInput('show_error_bars', 'Show 95% confidence intervals (error bars)', value = TRUE)
                                )
                            )
                        )
               ),
               
               tabPanel('Statistics',
                        
                        sidebarLayout(
                            sidebarPanel(
                                h4('Reference sample'),
                                uiOutput('ref_sample_select'),
                                h4('Adjust p-values for multiple comparisons'),
                                selectInput('p_adjust', label = 'Method',
                                            choices = c('No' = 'no',
                                                        'Holm' = 'holm',
                                                        'Hochberg' = 'hochberg',
                                                        'Hommel' = 'hommel',
                                                        'Bonferroni' = 'bonferroni',
                                                        'Benjamini & Hochberg' = 'BH',
                                                        'Benjamini & Yekutieli' = 'BY'),
                                            selected = 'bonferroni'),
                            width = 2),
                            mainPanel(
                                wellPanel(
                                    fluidRow(column(7,
                                                    h3('Vmax'),
                                                    tableOutput('vmax_stat')),
                                             column(4,
                                                    br(), br(),
                                                    downloadButton('save_vmax_data', 'Save Data', icon = icon('file-excel'))
                                             ))
                                ),
                                wellPanel(
                                    fluidRow(column(7,
                                                    h3('Km'),
                                                    tableOutput('km_stat')),
                                            column(4,
                                                   br(), br(),
                                                    downloadButton('save_km_data', 'Save Data', icon = icon('file-excel'))
                                                    ))

                                )
                            )
                        )
                ),
               
               tabPanel('Report',
                        
                        sidebarLayout(
                            sidebarPanel(
                                h4('Report components'), br(),
                                checkboxGroupInput('report_comps',
                                                   label = 'Select items to include:',
                                                   choices = c('Standard plot' = 'std_plot',
                                                               'Parameters of Calibration curves' = 'std_pars',
                                                               'Progress Curves' = 'progress_curves',
                                                               'Velocity Data' = 'velo_data',
                                                               'Michaelis-Menten Plots' = 'mm_plots',
                                                               'Km vs Vmax plot' = 'km_vmax_plot',
                                                               'Statistics' = 'stat'),
                                                   selected = c('std_plot',
                                                                'std_pars',
                                                                'progress_curves',
                                                                'velo_data',
                                                                'mm_plots',
                                                                'km_vmax_plot',
                                                                'stat')),
                                width = 2),
                            mainPanel(
                                h3('Report'),
                                dateInput('date', 'Date', width = '100px', weekstart = 1, format = 'dd.mm.yyyy'),
                                textInput('report_title', 'Title', width = '500px'),
                                downloadButton('save_report', 'Save Report', icon = icon('file-word'))
                                )
                        )
                        ),
               
               navbarMenu('Utilities',
                          
                          # tabPanel('Experiment Statistics',
                          #          
                          #          sidebarLayout(
                          #              sidebarPanel(h4('Statistic approach'),
                          #                           selectInput('stat_appr', label = 'Select approach',
                          #                                       choices = c('Non-linear Mixed Effect Model' = 'nlme',
                          #                                                   'ANOVA' = 'anova'),
                          #                                       selected = 'nlme'),
                          #                           width = 2),
                          #              mainPanel(uiOutput('exp_stat_win'))
                          #           )
                          #              
                          # ),
                          
                          tabPanel('Brightness Difference',
                                   
                                   sidebarLayout(
                                       sidebarPanel(h4('Save Template'),
                                                    downloadButton('save_bright_template', 'Download', icon = icon('file-excel')), br(), br(),
                                                    h4('Load data'),
                                                    fileInput('br_table_file', label = 'Choose file:', accept = c('.csv', '.xlsx')),
                                                    width = 2),
                                       mainPanel(h3('Brightness Difference Between Substrate and Product'), br(),
                                                 fluidRow(column(7,
                                                                 plotOutput('bright_diff_plot', width = "700px", height = "550px")),
                                                          column(3,
                                                                 verbatimTextOutput('br_diff'),
                                                                 tags$head(tags$style(HTML('#br_diff
                                                                                           {font-size: 20px;
                                                                                            font-family: "Courier New";
                                                                                            color: red}')
                                                                                      )
                                                                           )
                                                                 )
                                                          )
                                                 )
                                   )
                          ),
                          
                          tabPanel('Spectrum Analysis',
                                   
                                   sidebarLayout(
                                       sidebarPanel(h4('Save Template'),
                                                    downloadButton('save_spectrum_template', 'Download', icon = icon('file-excel')), br(), br(),
                                                    h4('Load data'),
                                                    fileInput('spectrum_table_file', label = 'Choose file:', accept = c('.csv', '.xlsx')),
                                                    checkboxInput('show_points', 'Show individual points', value = FALSE),
                                                    checkboxInput('log_scale', 'Log scale', value = FALSE),
                                                    checkboxInput('add_band', 'Add band', value = TRUE),
                                                    numericInput('bandwidth', 'Band width', value = 9, min = 1, max = 100, step = 1),
                                                    width = 2),
                                       mainPanel(h3('Spectrum Analysis'), br(),
                                                 fluidRow(column(7,
                                                                 plotOutput('spectrum_plot', width = "700px", height = "550px")
                                                                 ),
                                                          column(3,
                                                                 verbatimTextOutput('br_max'),
                                                                 tags$head(tags$style(HTML('#br_max
                                                                                           {font-size: 20px;
                                                                                            font-family: "Courier New";
                                                                                            color: red}')
                                                                                      )
                                                                           )
                                                                 )
                                                          )
                                                 
                                                 )
                                   )
                          ),
                          tabPanel('Assay modelling',
                                   sidebarLayout(
                                       sidebarPanel(h4('Substrate concentration'),
                                                    numericInput('substrate_start', 'Starting concentration, µM',
                                                                 value = 1000, min = 20, max = 10000, step = 20),
                                                    numericInput('substrate_step', 'Titration step',
                                                                 value = 2, min = 2, max = 15, step = 1),
                                                    numericInput('n_steps', 'Number of steps',
                                                                 value = 8, min = 3, max = 20, step = 1),
                                                    checkboxInput('add_ts', 'Add Test Sample', value = FALSE),
                                                    width = 2),
                                       mainPanel(h3('Assay Modeling'),
                                                 h4('Substrate titration sequence'),
                                                 verbatimTextOutput('titration_steps'),
                                                 fluidRow(column(4,
                                                                 h4('Reference Sample'),
                                                                 numericInput('ref_km', 'Km', value = 10, min = 1.0, max = 2000, step = 0.1),
                                                                 numericInput('ref_vmax', 'Vmax', value = 0.5, min = 0.05, max = 50, step = 0.05)),
                                                          column(4,
                                                                 conditionalPanel(condition = 'input.add_ts == true',
                                                                                  h4('Test Sample'),
                                                                                  numericInput('ts_km', 'Km', value = 10, min = 1.0, max = 2000, step = 0.1),
                                                                                  numericInput('ts_vmax', 'Vmax', value = 0.5, min = 0.05, max = 50, step = 0.05)))),
                                                 plotOutput('modelling_plot', width = '700px', height = '550px')
                                       )
                                 )
                          )
               ),
               
               tabPanel('Sample Data Sets',
                        sidebarLayout(
                            sidebarPanel(
                                selectInput('dataset', label = 'Choose Data Set',
                                            choices = setNames(names(example_sets),
                                                               sapply(example_sets, `[[`, 'label')),
                                            selected = '7_10_11'),
                                actionButton('load_dataset', 'Load into the app', icon = icon('upload')),
                                helpText('Or download the files below and upload them yourself.'),
                                width = 2),
                            mainPanel(
                                uiOutput('data_sets_ui')
                            )),
                        icon = icon('file-excel')
               ),
               
               tabPanel('User Manual',
                        
                        tags$iframe(style = "height:800px; width:100%;scrolling=yes", 
                                    src = 'User Manual.pdf?raw=1', type="application/pdf"),
                        
                        icon = icon('file-pdf')
               ),
               
               tabPanel('About',
                        
                        sidebarLayout(
                            sidebarPanel(tags$img(src='GU logo.jpg'),
                                         h3('Gothenburg,\nSweden\n2021'),
                                         width = 2),
                            mainPanel(br(), br(), br(),
                                      h4("This application was designed by Ilya Smirnov, a postdoc in Davide Angeletti's group."), br(),
                                      h4('The source code for this App is published in my GitHub page:'),
                                      h4(a('https://github.com/ilya-v-smirnov/Kinetic-MUNANA-App', href = 'https://github.com/ilya-v-smirnov/Kinetic-MUNANA-App')), br(),
                                      h4('Please, report problems or suggestions for improvement by email:'),
                                      h4(a('davide.angeletti@gu.se', href='mailto:davide.angeletti@gu.se'),
                                         ' or ',
                                         a('smirnov.iv.mail@gmail.com', href = 'mailto:smirnov.iv.mail@gmail.com')),
                                      br(), br(),
                                      plotOutput('visits')
                                      )
                                      )
                        )
    )
)


server <- function(input, output, session) {
    
    ###### GLOBAL OBJECTS ######
    
    std_fname <- character()
    smpl_fname <- character()
    rfu_fname <- character()
    result_table_df <- NULL
    nls_models_list <- list()
    
    
    ###### VISIT STAT ######
    
    fname <- 'visit_stat.csv'
    if (file.exists(fname)) {
        visit_table <- read.csv(fname, sep = ';', dec = ',')
    } else {
        visit_table <- data.frame(
            date = character(),
            n = integer()
        )
    }
    today <- as.character(Sys.Date())
    n <- visit_table$n[visit_table$date == today]
    if (length(n) == 0) {
        visit_table <- rbind(
            visit_table,
            data.frame(date = today,
                       n = 1)
        )
    } else {
        visit_table$n[visit_table$date == today] <- n + 1
    }
    write.table(visit_table, fname, sep = ';', dec = ',', row.names = FALSE)
    
    ###### LOADING FILES TAB ######
    
      ### SIDE BAR PANEL ###
    
    output$save_st_table <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), '_standard_table', ".xlsx")
        },
        content = function(file) {
            save_standard_template(file,
                                   columns = input$st_table_from:input$st_table_to,
                                   open_file = FALSE)
        }
    )
    
    output$save_sample_table <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), '_sample_table', ".xlsx")
        },
        content = function(file) {
            save_sample_template(file,
                                 columns = input$sample_table_from:input$sample_table_to,
                                 open_file = FALSE)
        }
    )
    
    output$save_RFU_table <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), '_RFU_table', ".xlsx")
        },
        content = function(file) {
            save_RFU_template(file,
                              open_file = FALSE)
        }
    )
    
    
      ### DATA SOURCES ###
    
    # Each slot holds list(path, name): either an uploaded file or an example file.
    data_src <- reactiveValues(std = NULL, smpl = NULL, rfu = NULL,
                               br = NULL, spectrum = NULL)
    
    set_upload <- function(slot, file) {
        if (!is.null(file)) data_src[[slot]] <- list(path = file$datapath, name = file$name)
    }
    observeEvent(input$st_table_file,       set_upload('std', input$st_table_file))
    observeEvent(input$sample_table_file,   set_upload('smpl', input$sample_table_file))
    observeEvent(input$RFU_table_file,      set_upload('rfu', input$RFU_table_file))
    observeEvent(input$br_table_file,       set_upload('br', input$br_table_file))
    observeEvent(input$spectrum_table_file, set_upload('spectrum', input$spectrum_table_file))
    
    load_example <- function(id) {
        ex <- example_sets[[id]]
        for (slot in names(ex$files)) {
            data_src[[slot]] <- list(path = file.path(ex$dir, ex$files[[slot]]),
                                     name = paste0(ex$files[[slot]], ' (example: ', ex$label, ')'))
        }
        target <- switch(ex$type,
                         'kinetic' = 'Loading files',
                         'br_diff' = 'Brightness Difference',
                         'spectra' = 'Spectrum Analysis')
        if (ex$type == 'kinetic') updateSelectInput(session, 'time_format', selected = 'excel')
        updateNavbarPage(session, 'main_tabs', selected = target)
        showNotification(paste('Example data loaded:', ex$label), type = 'message')
    }
    observeEvent(input$load_example_kinetic, load_example(input$example_kinetic))
    observeEvent(input$load_dataset, load_example(input$dataset))
    
    output$std_source  <- renderText({ req(data_src$std);  paste('File:', data_src$std$name) })
    output$smpl_source <- renderText({ req(data_src$smpl); paste('File:', data_src$smpl$name) })
    output$rfu_source  <- renderText({ req(data_src$rfu);  paste('File:', data_src$rfu$name) })
    
    
      ### MAIN PANEL ###
    
    standard_data <- reactive({
        src <- data_src$std
        req(src)
        std_fname <<- src$name
        read_standard_table(src$path)
    })
    
    output$standard_table <- renderTable({
        standard_data()[1:10,]
    })
    
    sample_data <- reactive({
        src <- data_src$smpl
        req(src)
        smpl_fname <<- src$name
        read_sample_table(src$path)
    })
    
    output$sample_table <- renderTable({
        sample_data()[1:10,]
    })
    
    
    RFU_data <- reactive({
        src <- data_src$rfu
        req(src)
        rfu_fname <<- src$name
        read_RFU_data_table(src$path, input$time_format)
    })
    
    output$RFU_table <- renderTable({
        RFU_data()[1:10,]
    })
    
    
    ###### STANDARD TAB ######
    
       ### SIDE BAR PANEL ###
    
    bright_value <- reactive({
        if (input$bright_check == FALSE) return()
        input$bright
    })
    
    assay_obj <- eventReactive(input$calculate, {
        result_table_df <<- data.frame()
        nls_models_list <<- list()
        assay(standard_data = standard_data(),
              sample_data = sample_data(),
              RFU_data = RFU_data(),
              calibration_method = input$calib_method,
              bright = bright_value())
    })
    
    velo_table <- eventReactive(input$calculate, {
        model_progress_curves(assay_obj())
    })
    
    
       ### MAIN PANEL ###
    
    std_plot <- reactive({
        show_standard_data(assay_obj(), input$standard_plot_mode)
    })
    
    output$standard_plot <- renderPlot({
        std_plot()
    })
    
    int_plot <- reactive({
        if (!input$int_edit_check) {
            plot <- show_calibration_pars(assay_obj(),
                                          parameter = 'intercept',
                                          y_limits = c(NA, NA))
        } else {
            plot <- show_calibration_pars(assay_obj(),
                                          parameter = 'intercept',
                                          y_limits = c(input$int_y_min, input$int_y_max))
        }
        plot
    })
    
    output$plot_intercept <- renderPlot({
        int_plot()
    })
    
    slope_plot <- reactive({
        if (!input$slope_edit_check) {
            plot <- show_calibration_pars(assay_obj(),
                                          parameter = 'slope',
                                          y_limits = c(NA, NA))
        } else {
            plot <- show_calibration_pars(assay_obj(),
                                          parameter = 'slope',
                                          y_limits = c(input$slope_y_min, input$slope_y_max))
        }
        plot
    })
    
    output$plot_slope <- renderPlot({
        slope_plot()
    })
    
    rsq_plot <- reactive({
        if (!input$rsq_edit_check) {
            plot <- show_calibration_pars(assay_obj(),
                                          parameter = 'Rsq',
                                          y_limits = c(NA, NA))
        } else {
            plot <- show_calibration_pars(assay_obj(),
                                          parameter = 'Rsq',
                                          y_limits = c(input$rsq_y_min, input$rsq_y_max))
        }
        plot
    })
    
    output$plot_Rsq <- renderPlot({
        rsq_plot()
    })
    
    
    ###### PROGRESS CURVES TAB ######
    
      ### MAIN PANEL ###
    
    
    # https://gist.github.com/wch/5436415/
    progress_curves_plots <- reactive({
        progress_curves <- show_progress_curves(assay_obj(),
                                                mode = input$prog_curve_mode,
                                                show_velocities = input$add_velo,
                                                curve_models = velo_table())
        for (nm in names(progress_curves)) {
            local({
                loc_nm <- nm
                output[[loc_nm]] <- renderPlot({
                    progress_curves[[loc_nm]]
                })
                
            })
        }
        progress_curves
    })
    
    output$plot_progress_curves <- renderUI({
        plot_list <- list()
        for (nm in names(progress_curves_plots())) {
            plot_list[[nm]] <- plotOutput(nm, width = "700px", height = "550px")
        }
        do.call(tagList, plot_list)
    })
    
    
    ###### MM MODELS TAB ######
    
      ### SIDE PANEL ###
    
    sample_list <- reactive({
        sl <- unique(velo_table()$name)
        if (length(sl) < 2) {
            updateCheckboxGroupInput(session, 'report_comps',
                                     choices = c('Standard plot' = 'std_plot',
                                                 'Parameters of Calibration curves' = 'std_pars',
                                                 'Progress Curves' = 'progress_curves',
                                                 'Velocity Data' = 'velo_data',
                                                 'Michaelis-Menten Plots' = 'mm_plots'),
                                     selected = c('std_plot',
                                                  'std_pars',
                                                  'progress_curves',
                                                  'velo_data',
                                                  'mm_plots'))
            hideTab('main_tabs', target = 'Statistics')
        } else {
            updateCheckboxGroupInput(session, 'report_comps',
                                     choices = c('Standard plot' = 'std_plot',
                                                 'Parameters of Calibration curves' = 'std_pars',
                                                 'Progress Curves' = 'progress_curves',
                                                 'Velocity Data' = 'velo_data',
                                                 'Michaelis-Menten Plots' = 'mm_plots',
                                                 'Km vs Vmax plot' = 'km_vmax_plot',
                                                 'Statistics' = 'stat'),
                                     selected = c('std_plot',
                                                  'std_pars',
                                                  'progress_curves',
                                                  'velo_data',
                                                  'mm_plots',
                                                  'km_vmax_plot',
                                                  'stat'))
            showTab('main_tabs', target = 'Statistics')
        }
        sl
    })
    
    output$sample_list <- renderUI({
        selectInput('sample_list_select', 'Sample',
                    choices = sample_list(),
                    selected = sample_list()[1])
    })
    
      ### MAIN PANEL ###
    
    current_velo_table <- reactive({
        vt <- velo_table()
        if (dim(vt)[1] > 0) {
            return(subset(velo_table(), name == input$sample_list_select))
        }
    })
    
    output$save_current_velocity_table <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), '_', input$sample_list_select, "_velocity data.xlsx")
        },
        content = function(file) {
            df <- current_velo_table()
            save_table(df, file, open_file = FALSE)
        }
    )
    
    output$save_all_velocity_table <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), "_velocity data.xlsx")
        },
        content = function(file) {
            df <- velo_table()
            save_table(df, file, open_file = FALSE)
        }
    )
    
    output$velo_table_output <- renderTable({
        current_velo_table()
    }, digits = 3)
    
    
    last_sample_value <- character(0)
    
    current_nls_model <- reactive({
        req(current_velo_table())
        guess <- guess_vmax_km(current_velo_table())
        vmax = guess[1]
        km = guess[2]
        req(vmax, km)
        if (length(last_sample_value) == 0 & !is.na(vmax) & !is.na(km)) {
            updateNumericInput(session, 'Vmax', value = signif(vmax, 4))
            updateNumericInput(session, 'Km', value = signif(km, 4))
            last_sample_value <<- input$sample_list_select
        }
        if (input$manual_vmax_km) {
            if (input$sample_list_select != last_sample_value) {
                updateNumericInput(session, 'Vmax', value = signif(vmax, 4))
                updateNumericInput(session, 'Km', value = signif(km, 4))
                last_sample_value <<- input$sample_list_select
            }
            vmax = input$Vmax
            km = input$Km
        }
        nls_model <- get_nls(current_velo_table(), vmax = vmax, km = km)
        if (!is.null(input$sample_list_select)) {
            nls_models_list[[input$sample_list_select]] <<- nls_model
        }
        nls_model
    })
    
    output$mm_plot <- renderPlot({
        req(current_velo_table())
        model <- if (input$add_mm_line) current_nls_model() else NULL
        show_mm_plot(current_velo_table(), model = model)
    })
    
    output$nls_model_text <- renderUI({
        text <- capture.output(current_nls_model())
        HTML(paste('<b>', text, '</b>', collapse = '<br/>'))
    })
    
    Vmax <- reactive({
        if (is.null(current_nls_model())) return(c(0, 0, 0))
        get_coef_ci(current_nls_model(), 'Vmax')
    })
    
    output$Vmax_out <- renderText({
        val <- Vmax()
        if (all(val == 0)) return('')
        paste0('Vmax = ', val[1], ' (', val[2], '-', val[3], ')')
    })
    
    Km <- reactive({
        if (is.null(current_nls_model())) return(c(0, 0, 0))
        get_coef_ci(current_nls_model(), 'Km')
    })
    
    output$Km_out <- renderText({
        val <- Km()
        if (all(val == 0)) return('')
        paste0('Km = ', val[1], ' (', val[2], '-', val[3], ')')
    })
    
    
    result_table <- reactive({
        # auto calculation of result table
        req(velo_table())
        req(Km())
        req(Vmax())
        if (dim(result_table_df)[1] == 0) {
            s_list <- sample_list()
            len <- length(s_list)
            result_table_df <<- init_result_table(s_list)
            for (smpl in s_list) {
                v_data <- subset(velo_table(), name == smpl)
                guess <- guess_vmax_km(v_data)
                nls <- get_nls(v_data,
                               vmax = guess[1],
                               km = guess[2])
                nls_models_list[[smpl]] <<- nls
                Vmax_coef <- get_coef_ci(nls, 'Vmax')
                Km_coef <- get_coef_ci(nls, 'Km')
                result_table_df <<- edit_result_table(result_table_df,
                                                      name = smpl,
                                                      Vmax = Vmax_coef[1],
                                                      Vmax_lower = Vmax_coef[2],
                                                      Vmax_upper = Vmax_coef[3],
                                                      Km = Km_coef[1],
                                                      Km_lower = Km_coef[2],
                                                      Km_upper = Km_coef[3])
            }
        # manual correction of results
        } else {
            smpl <- input$sample_list_select
            result_table_df <<- edit_result_table(result_table_df,
                                                  name = smpl,
                                                  Vmax = Vmax()[1],
                                                  Vmax_lower = Vmax()[2],
                                                  Vmax_upper = Vmax()[3],
                                                  Km = Km()[1],
                                                  Km_lower = Km()[2],
                                                  Km_upper = Km()[3])
            
        }
        result_table_df
    })

    output$result_table <- renderTable({
        result_table()
    }, digits = 3)
    
    output$save_mm_table <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), "_mm data.xlsx")
        },
        content = function(file) {
            df <- result_table()
            save_table(df, file, open_file = FALSE)
        }
    )
    
    
    ###### PLOTS TAB ######
    
      ### SIDE PANEL ###
    
    output$sample_check_list <- renderUI({
        sl <- sample_list()
        checkboxGroupInput('samples_check', label = 'Add to plot only:',
                           choices = sl, selected = sl)
    })
    
      ### MAIN PANEL ###
    
    mm_plots_layout <- reactive({
        # wait until the sample check list matches the current data
        sc <- input$samples_check
        req(is.null(sc) || all(sc %in% velo_table()$name))
        show_mm_plots_layout(velo_table(), nls_models_list, input$samples_check)
    })
    
    output$mm_plots_layout <- renderPlot({
        mm_plots_layout()
    })
    
    sub_result_table <- reactive({
        req(velo_table())
        if (is.null(input$samples_check)) {
            sub_df <- subset(result_table(), Km != 0)
        } else {
            sub_df <- subset(result_table(), name %in% input$samples_check)
        }
        sub_df
    })
    
    output$result_table_selected <- renderTable({
        subset(sub_result_table(), select = c(name, Vmax, Km))
    })
    
    km_vmax_plot <- reactive({
        show_km_vmax(sub_result_table(), input$show_error_bars)
    })
    
    output$km_vmax_plot <- renderPlot({
        km_vmax_plot()
    })
    
    
    ###### STATSTICS TAB ######
    
      ### SIDE PANEL ###
    
    output$ref_sample_select <- renderUI({
        sl <- sample_list()
        selectInput('ref_sample', 'Sample',
                    choices = sl, selected = sl[1])
    })
    
      ### MAIN PANEL ###
    
    get_stat <- reactive({
        vd <- velo_table()
        rt <- result_table()
        # wait until the reference sample list matches the current data
        req(input$ref_sample %in% vd$name)
        if (dim(vd)[1] > 0 & dim(rt)[2] & !is.null(input$ref_sample)) {
            stat <- compare_vmax_km(velo_data = velo_table(),
                                    vmax_km_data = result_table(),
                                    ref_sample = input$ref_sample,
                                    p.adjust_method = input$p_adjust)
        } else return(NULL)
        stat
    })
    
    output$vmax_stat <- renderTable({
        get_stat()[[1]]
    }, digits = 4)
    
    output$save_vmax_data <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), "_vmax stat.xlsx")
        },
        content = function(file) {
            df <- get_stat()[[1]]
            save_table(df, file, open_file = FALSE)
        }
    )
    
    output$km_stat <- renderTable({
        get_stat()[[2]]
    }, digits = 4)
    
    output$save_km_data <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), "_km stat.xlsx")
        },
        content = function(file) {
            df <- get_stat()[[2]]
            save_table(df, file, open_file = FALSE)
        }
    )
    
    
    ###### REPORT TAB ######
    
      ### MAIN PANEL ###
    
    output$save_report <- downloadHandler(
        filename = function() {
            paste0(Sys.Date(), '_report.docx')
        },
        content = function(file) {
            save_report(file,
                        date = as.character(input$date),
                        title = input$report_title,
                        std_fname = std_fname,
                        smpl_fname = smpl_fname,
                        rfu_fname = rfu_fname,
                        calib_method = input$calib_method,
                        bright_check = input$bright_check,
                        bright_diff = input$bright,
                        standard_plot = std_plot(),
                        slope_plot = slope_plot(),
                        int_plot = int_plot(),
                        rsq_plot = rsq_plot(),
                        progress_curves = progress_curves_plots(),
                        velo_data_table = velo_table(),
                        mm_plots = mm_plots_layout(),
                        result_table = result_table(),
                        km_vmax_plot = km_vmax_plot(),
                        vmax_stat_table = get_stat()[[1]],
                        km_stat_table = get_stat()[[2]],
                        padjust = input$p_adjust,
                        items_to_include = input$report_comps)
        }
    )
    
    ###### UTILITIES ######
    
    #### BRIGHTNESS DIFFERENCE ####
    
    output$save_bright_template <- downloadHandler(
        filename = function() {
            'brightness_difference.xlsx'
        },
        content = function(file) {
            save_brightdiff_template(file)
        }
    )
    
    bright_diff_obj <- reactive({
        src <- data_src$br
        req(src)
        calculate_bright_diff(src$path)
    })    

    output$br_diff <- renderText({
        result <- bright_diff_obj()
        paste('Difference:', result[[1]], 'times')
    })
        
    output$bright_diff_plot <- renderPlot({
        result <- bright_diff_obj()
        result[[2]]
    })
    
    
    #### SPECTRUM ANALYSIS ####
    
    output$save_spectrum_template <- downloadHandler(
        filename = function() {
            'spectrum_analysis.xlsx'
        },
        content = function(file) {
            save_spectrum_template(file)
        }
    )
    
    spectrum_obj <- reactive({
        src <- data_src$spectrum
        req(src)
        input$bandwidth
        spectrum_analysis(src$path,
                          show_points = input$show_points,
                          log_scale = input$log_scale,
                          add_band = input$add_band,
                          bandwidth = input$bandwidth)
    })   
    
    output$br_max <- renderText({
        result <- spectrum_obj()
        paste('Emission max:', result[[1]], 'nm')
    })
    
    output$spectrum_plot <- renderPlot({
        result <- spectrum_obj()
        result[[2]]
    })
    
    
    #### ASSAY MODELLING ####
    
    output$titration_steps <- reactive({
        steps <- substrate_titration(input$substrate_start, input$substrate_step, input$n_steps)
        paste(steps, collapse = ' ')
    })
    
    mod_plot <- reactive({
        show_modelling_plot(start_conc = input$substrate_start,
                            titr_step = input$substrate_step,
                            n_steps = input$n_steps,
                            Km1 = input$ref_km,
                            Vmax1 = input$ref_vmax,
                            Km2 = ifelse(input$add_ts, input$ts_km, NA),
                            Vmax2 = ifelse(input$add_ts, input$ts_vmax, NA))
    })

    output$modelling_plot <- renderPlot({
        mod_plot()
    })
    
    
    ###### SAMPLE DATA SETS TAB ######
    
    data_sets_view <- reactive({
        switch(input$dataset,
               '7_10_11' = wellPanel(
                  h3('PR8 + NPR-07/10/11'),
                  br(),
                  h4('Description:'),
                  br(),
                  h5('Kinetic MUNANA assay was carried out with PR8 virus in the presence of anti-NA MAbs NPR-07, NPR-10, and NPR-11 (10 µg/ml).'),
                  h5('PR8 virus alone and PR8 virus in the presence of irrelevant IgG antibody were incubated in control experiments.'),
                  h5('The data set contains three tables necessary for the assay. Upload these tables in the first tab.'),
                  br(),
                  h4('Data:'),
                  br(),
                  fluidRow(
                      column(3,
                             downloadButton('save_button1', 'Download Standard Table', icon = icon('file-excel'))),
                      column(3,
                             downloadButton('save_button2', 'Download Sample Table', icon = icon('file-excel'))),
                      column(3,
                             downloadButton('save_button3', 'Download RFU Table', icon = icon('file-excel'))))
               ),
               '5_7_11' = wellPanel(
                    h3('PR8 + NPR-05/07/11'),
                    br(),
                    h4('Description:'),
                    br(),
                    h5('Kinetic MUNANA assay was carried out with PR8 virus in the presence of anti-NA MAbs NPR-05, NPR-07, and NPR-11 (10 µg/ml).'),
                    h5('PR8 virus was incubated in the presence of irrelevant IgG antibody in a control experiment.'),
                    h5('The data set contains three tables necessary for the assay. Upload these tables in the first tab.'),
                    br(),
                    h4('Data:'),
                    br(),
                    fluidRow(
                        column(3,
                               downloadButton('save_button1', 'Download Standard Table', icon = icon('file-excel'))),
                        column(3,
                               downloadButton('save_button2', 'Download Sample Table', icon = icon('file-excel'))),
                        column(3,
                               downloadButton('save_button3', 'Download RFU Table', icon = icon('file-excel'))))                  
               ),
               'spectra' = wellPanel(
                    h3('4-MU & MUNANA spectra'),
                    br(),
                    h4('Description:'),
                    br(),
                    h5('4-MU and MUNANA were excited by ultraviolet light with wavelength 355±9 nm.'),
                    h5('Their fluorescence was recorded at the range of wavelengts from 400 to 500 nm.'),
                    h5('Upload this data to Utilities/Spectrum Analysis to see their emmission spectra overlaid.'),
                    br(),
                    h4('Data:'),
                    br(),
                    downloadButton('save_button1', 'Download Spectra', icon = icon('file-excel'))
               ),
               'br_diff' = wellPanel(
                    h3('Brightness Difference'),
                    br(),
                    h4('Description:'),
                    br(),
                    h5('Serial dilutions of 4-MU and MUNANA with known concentrations of both were prepared to estimate their brightneass difference.'),
                    h5('Upload this data to Utilities/Brightness Difference to calculate the brightness difference correction coefficient.'),
                    br(),
                    h4('Data:'),
                    br(),
                    downloadButton('save_button1', 'Download Brightness Data', icon = icon('file-excel'))
               ))
    })

    
    output$data_sets_ui <- renderUI({
        data_sets_view()
    })
    
    
    # Named vector: download file name = path of the example file
    sample_data_set <- reactive({
        ex <- example_sets[[input$dataset]]
        dl_names <- c(std = 'Standard table.xlsx', smpl = 'Sample table.xlsx', rfu = 'RFU data.xlsx')
        files <- ex$files
        nms <- ifelse(names(files) %in% names(dl_names), dl_names[names(files)], files)
        setNames(file.path(ex$dir, files), nms)
    })
    
    output$save_button1 <- downloadHandler(
        filename = function() {
            names(sample_data_set())[1]
        },
        content = function(file) {
            fname <- sample_data_set()[1]
            data <- read_table(fname)
            save_table(data, file, open_file = FALSE)
        }
    )
    
    output$save_button2 <- downloadHandler(
        filename =  function() {
            names(sample_data_set())[2]
        },
        content = function(file) {
            fname <- sample_data_set()[2]
            data <- read_table(fname)
            save_table(data, file, open_file = FALSE)
        }
    )
    
    output$save_button3 <- downloadHandler(
        filename =  function() {
            names(sample_data_set())[3]
        },
        content = function(file) {
            fname <- sample_data_set()[3]
            data <- read_table(fname)
            save_table(data, file, open_file = FALSE)
        }
    )
    
    
    ###### ABOUT TAB ######
    
    
    output$visits <- {
        renderPlot({
            n_visits <- sum(visit_table$n)
            plot <- ggplot(visit_table, aes(as.Date(date), n)) +
                geom_line(color = 'darkblue') +
                plot_theme +
                theme(plot.title = element_text(size = 18)) +
                labs(x = 'Date', y = 'Number of visits') +
                ggtitle(paste('Total number of visits:', n_visits), )
            plot
        })
    }

}


shinyApp(ui, server)
