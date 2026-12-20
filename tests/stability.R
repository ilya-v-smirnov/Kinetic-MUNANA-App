# Run with Rscript tests/stability.R from the project root.
source('App.R')
set.seed(1)

expect_error <- function(expr, pattern = '') {
    error <- tryCatch({ force(expr); NULL }, error = identity)
    stopifnot(inherits(error, 'error'), grepl(pattern, conditionMessage(error), fixed = TRUE))
}

check_inputs <- function() {
    path <- tempfile(fileext = '.xlsx')
    on.exit(unlink(path))
    write <- function(df) writexl::write_xlsx(df, path)
    write(data.frame(well = 'A1', substrate_conc = 1))
    expect_error(read_sample_table(path), 'name')
    write(data.frame(well = c('A1', 'A2'), name = 'A', substrate_conc = c(1, NA)))
    expect_error(read_sample_table(path), 'substrate_conc')
    write(data.frame(well = c('A1', 'A2'), type = 'standard', conc = c(1, NA)))
    expect_error(read_standard_table(path), 'conc')
    write(data.frame(Time = c(0, NA), A1 = 1:2))
    expect_error(read_RFU_data_table(path, 'min'), 'Time')
    stopifnot(!length(show_progress_curves(list(progress_curves = data.frame()),
                                          mode = 'by sample & conc')))
}
check_inputs()

session_defaults <- list(
    time_format = 'excel', calib_method = 'log-linear', bright_check = FALSE,
    bright = 250, standard_plot_mode = 'averaged', prog_curve_mode = 'by sample',
    add_velo = TRUE, int_edit_check = FALSE, slope_edit_check = FALSE,
    rsq_edit_check = FALSE, manual_vmax_km = FALSE, add_mm_line = TRUE,
    show_error_bars = TRUE, p_adjust = 'bonferroni', date = Sys.Date(),
    report_title = 'Demo', dataset = '7_10_11', show_points = FALSE,
    log_scale = FALSE, add_band = TRUE, bandwidth = 9,
    substrate_start = 1000, substrate_step = 2, n_steps = 8,
    ref_km = 35, ref_vmax = 0.15, add_ts = FALSE,
    report_comps = c('std_plot', 'std_pars', 'progress_curves', 'velo_data',
                     'mm_plots', 'km_vmax_plot', 'stat')
)

testServer(server, {
    do.call(session$setInputs, session_defaults)
    for (i in seq_along(kinetic_examples)) {
        id <- kinetic_examples[[i]]
        session$setInputs(example_kinetic = id, load_example_kinetic = i)
        if (i > 1) expect_error(output$save_report, 'Inputs changed')
        session$setInputs(calculate = i)
        ids <- sample_list()
        session$setInputs(sample_list_select = ids[1], samples_check = ids, ref_sample = ids[1])
        results <- complete_results()
        count <- c(5L, 4L)[i]
        stopifnot(length(ids) == count, nrow(results) == count,
                  all(is.finite(as.matrix(results[, -1]))),
                  length(progress_curves_plots()) == count,
                  all(vapply(get_stat(), nrow, integer(1)) == count),
                  length(unique(mm_plots_layout()$layers[[2]]$data$name)) == count)
        for (key in c('standard_plot', 'plot_intercept', 'plot_slope', 'plot_Rsq',
                      'mm_plot', 'mm_plots_layout', 'km_vmax_plot', 'result_table',
                      'vmax_stat', 'km_stat', 'nls_model_text', 'Vmax_out', 'Km_out')) {
            stopifnot(!is.null(output[[key]]))
        }
        xlsx <- openxlsx::read.xlsx(output$save_mm_table)
        stopifnot(isTRUE(all.equal(xlsx, results)),
                  nrow(openxlsx::read.xlsx(output$save_all_velocity_table)) == nrow(velo_table()),
                  nrow(openxlsx::read.xlsx(output$save_current_velocity_table)) == nrow(current_velo_table()),
                  nrow(openxlsx::read.xlsx(output$save_vmax_data)) == count,
                  nrow(openxlsx::read.xlsx(output$save_km_data)) == count)
        doc <- officer::docx_summary(officer::read_docx(output$save_report))
        stopifnot(all(ids %in% doc$text), any(grepl(example_sets[[id]]$label, doc$text, fixed = TRUE)))
        message(id, ': plots, statistics, XLSX and DOCX passed')
    }

    # Compare a reference with an apostrophe against the same data under the original name.
    vd <- velo_table()
    vd$name <- as.character(vd$name)
    vd$name[vd$name == ids[1]] <- results$name[1] <- "O'Brien"
    comparison <- compare_vmax_km(vd, results, "O'Brien")
    stopifnot(isTRUE(all.equal(sort(comparison$Km$p.value), sort(get_stat()$Km$p.value))))

    session$setInputs(calib_method = 'linear')
    expect_error(output$save_mm_table, 'Inputs changed')
    session$setInputs(calib_method = 'log-linear', calculate = 3)
    session$setInputs(manual_vmax_km = TRUE, Vmax = 0, Km = 0)
    stopifnot(is.na(result_table()$Vmax[1]), all(is.finite(result_table()$Vmax[-1])),
              length(unique(mm_plots_layout()$layers[[2]]$data$name)) == count - 1)
    session$setInputs(sample_list_select = ids[2])
    expect_error(output$save_mm_table, 'Fit failed')
    expect_error(output$save_report, 'Fit failed')
    session$setInputs(sample_list_select = ids[1])
    session$setInputs(calculate = 4)
    stopifnot(!length(manual_guesses()), all(is.finite(complete_results()$Vmax)),
              length(unique(mm_plots_layout()$layers[[2]]$data$name)) == count)
    rf <- RFU_data()
    rf$RFU[rf$well == sample_data()$well[1]] <- NA_real_
    expect_error(assay(standard_data(), sample_data(), rf), 'RFU data')
    message('Invalidation, fit failure, recovery and input checks passed')

    session$setInputs(dataset = 'br_diff', load_dataset = 1)
    stopifnot(is.finite(bright_diff_obj()[[1]]), !is.null(output$bright_diff_plot))
    session$setInputs(dataset = 'spectra', load_dataset = 2)
    stopifnot(all(is.finite(spectrum_obj()[[1]])), !is.null(output$spectrum_plot))
    message('Both utility examples passed')
})
