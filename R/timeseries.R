#' @title FPS: Time-series: Update time-series
#' @author Tom Pearson
#' @description Updates the time-series data for each table or chart displayed
#'   in the statistical notice. The function reads in existing time-series data
#'   from CSV files and appends the latest survey data taken from the analysis
#'   so the full time-series is updated and ready to be used with the narrative
#'   functions. The updated data are also written back to disk.
#'
#' @param tbl_list A named list of data frames, where each data frame
#'   corresponds to a table's latest survey results.
#' @param questions A character vector of question identifiers to update (e.g.
#'   "Q17").
#' @param survey_year Numeric. The year of the latest survey data being added
#'   (defaults to the current year).
#' @param prev_timeseries_directory A string specifying the directory path containing
#'   the time-series CSV files in Databricks.
#' @param output_directory A string specifying the directory path of your
#'   pipeline's outputs folder in Databricks. 
#'   data is written back to the original directory to overwrite any existing
#'   time-series files there. Defaults to `FALSE`.
#' @param depreciated_qs A character vector detailing the names of the depreciated questions 
#'   that need adding to the table list and trasnfering to the output folder.
#'
#' @return A named list of updated time-series data frames, where each data
#'   frame includes both the time-series data and the latest survey data.
#'
#' @details
#' \itemize{
#'   \item Ensure response option names in the `name_responses` script match the column names in the time-series CSV files.
#'   \item Time-series CSV filenames should correspond to the question identifiers (e.g., "Q17_exclNA.csv").
#'   }
#'
#' @examples
#' #fps_update_timeseries(
#' #  tbl_list = s8_livestock_tbl_list,
#' #  questions = s8_livestock_ts_qs, prev_timeseries_directory = "path/to/timeseries/",
#' #  survey_year = 2023)
#'
#' @export
fps_update_timeseries <- function(tbl_list,
                                  questions,
                                  survey_year = as.numeric(format(Sys.Date(), "%Y")),
                                  prev_timeseries_directory,
                                  output_directory,
                                  depreciated_qs = NULL) {

  #testing======================================================================
  # tbl_list = s8_livestock_tbl_list
  # questions = s8_livestock_ts_qs
  # prev_timeseries_directory = ts_dir
  # survey_year = survey_year

  # tbl_list = testing_df
  # questions = "Q1"
  # prev_timeseries_directory = temp_dir
  # survey_year = 2024
  # output_directory <- paste0(tempdir(), "/")
  #validation===================================================================

  if (!is.list(tbl_list) && is.null(depreciated_qs)) {
    cli::cli_abort("`tbl_list` must be a named list of data frames.")
  }

  if (is.null(depreciated_qs) && (!is.character(questions) || length(questions) == 0)) {
    cli::cli_abort("`questions` must be a non-empty character vector.")
  }

  if (!is.numeric(survey_year) || length(survey_year) != 1) {
    cli::cli_abort("`survey_year` must be a single numeric value.")
  }

  if (!DefraUtils::exists_dash_dir(prev_timeseries_directory)) {
    cli::cli_abort("`prev_timeseries_directory` must be a valid directory path.")
  }

  if (!is.character(output_directory) ||length(output_directory) != 1 ) {
    cli::cli_abort("`output_directory` must be a character string.")
  }

  if(prev_timeseries_directory == output_directory) {
    cli::cli_abort("`output_directory` must be unique to `prev_timeseries_directory`")
  }

  if (!is.null(depreciated_qs) && (!is.character(depreciated_qs) || length(depreciated_qs) == 0)) {
    cli::cli_abort("`depreciated_qs` must be a non-empty character vector if included.")
  }

  tmp_tbl_list <- tbl_list

  questions_inc_dep_q <- c(questions, depreciated_qs)

  #set progress bar
  cli::cli_progress_bar("Update time-series progress", total = length(questions_inc_dep_q))
  for(i in seq_along(questions_inc_dep_q)) {

    q <- questions_inc_dep_q[i]

    #READ IN TS###################################################################
    #NOTE: The tables read in are copy-pasted from the time series into separate csv files for each question for speed. Actual values are pasted in, rather than % (i.e. 0.1 instead of 10%)

    tmp_fp <- paste(prev_timeseries_directory, paste0(q, ".csv"), sep ='/')

    if(DefraUtils::exists_dash_file(tmp_fp)) {

      tmp_ts <- DefraUtils::read_csv_from_volume(tmp_fp, show_col_types = FALSE)

      #backing up original time series in subdirectory before modification
      backup_dir <- paste(prev_timeseries_directory, "backup", sep ='/')
      if(!DefraUtils::exists_dash_dir(backup_dir)) {
        DefraUtils::create_dash_dir(backup_dir)
      }
      DefraUtils::write_csv_to_volume(tmp_ts,
        paste(backup_dir, paste0(q, ".csv"), sep = '/'),
        overwrite = TRUE
      )

      #FORMAT TS DATA###############################################################

      #format time series data the same as new data
      suppressWarnings(
        tmp_ts <-
          tmp_ts %>%
          dplyr::mutate(proportion = as.numeric(proportion),
                        ci = as.numeric(ci),
                        year = as.numeric(year),
                        value = proportion*100) %>%
          #IMPORTANT: ensuring only years before the current are contained within the time-series before binding the latest data
          dplyr::filter(year < survey_year)
      )

      ts_col_order <- colnames(tmp_ts)

    } else {

      ts_col_order <- c("response", "year", "proportion",  "ci", "value")

    }


    #BIND TS TO NEW DATA##########################################################
    #catches if the question is depreciated and hence not updated 
    if (!q %in% depreciated_qs) {
      tmp_tbl <-
      tmp_tbl_list[[q]] %>%
      #IMPORTANT: ensure only the latest year is used in the rest of the function (in case of accidentally running the function twice, for example)
      dplyr::filter(year == survey_year) %>%
      dplyr::mutate(proportion = value / 100,
                    ci = ci / 100)
    } 

    if (DefraUtils::exists_dash_file(tmp_fp) && !q %in% depreciated_qs) {

      #match column order
      tmp_tbl <-
        tmp_tbl %>%
        dplyr::select(dplyr::all_of(ts_col_order))

      #bind time series to new data
      tmp_ts <-
        rbind(tmp_ts,
              tmp_tbl)

    } else if (!q %in% depreciated_qs) {

      #reorder cols manually
      tmp_tbl <-
        tmp_tbl %>%
        dplyr::select(!!ts_col_order)

      #if no time series data, just keep latest year
      tmp_ts <- tmp_tbl

    }


    #WRITING TO FILE##############################################################

    tmp_ts_csv <-
      tmp_ts %>%
      dplyr::mutate(response = gsub("\\\n", "", response)) %>%
      dplyr::group_by(response) %>%
      dplyr::arrange(year)

    if(any(is.na(tmp_ts_csv$proportion[tmp_ts_csv$year == survey_year]))) {
      cli::cli_abort(paste0("Update time-series: NC values for the following responses to ", q, " in latest year: '",
                            unique(tmp_ts_csv$response[tmp_ts_csv$value[tmp_ts_csv$year == survey_year] == "nc"]),
                            "' - likely that time series response option names do not match those in the name responses script (i.e. you need to edit the response names in the name responses script so they match the time series)"))
    }


    #writing databricks============================================================
    if(!DefraUtils::exists_dash_dir(output_directory)) {
      DefraUtils::create_dash_dir(output_directory)
    }

    DefraUtils::write_csv_to_volume(tmp_ts_csv, 
      paste(output_directory, paste0(q, ".csv"), sep ='/'),
      overwrite = TRUE
    )

    cli::cli_alert_info(paste0("Time series for ", q, " written at: {.file {output_directory}}."))



    #ADDING BACK IN TO LIST OF TABLES FOR UPDATE#############################

    #add all data back into named list (from "name_responses" script)
    tmp_tbl_list[[q]] <- tmp_ts

    cli::cli_progress_update()

  }

  cli::cli_alert_success("Time series for section updated! Outputs can be found in R within `tbl_list`. Outputs are also written to file locally at: {.file {output_directory}}")

  return(tmp_tbl_list)

}


#' @title FPS: Time-series: Create timeseries figure
#' @author Asher Goldfeld
#' @description Creates a figure detailing the timeseries for each question.
#'   This is used within the `fps_update_timeseries_template()` function to add 
#'   figures in when adding the data to the graph. This works by saving the figure
#'   to a temporary directory.
#'
#' @param q_table Data frame. A data frame with the time series data with the 
#'   corresponding column names: response, year, proportion, ci, value.
#' @param tmp_fig_dir Character. A temporary file location to save the figure too.
#' @param fig_levels Character vector. Used to arrange the levels of colours in the plot.
#'
#' @return Saves the ggplot figure to the temp directory
#'
#' @details
#' \itemize{
#'   \item Ensure the col names within the `q_table` contain the correct names
#'   \item Ensure the `tmp_fig_dir` ends in '.../QX.png'
#'   }
#'
#' @export
fps_create_timeseries_figure <- function(q_table, tmp_fig_dir, fig_levels) {
  
  #Validation===================================================

  if (!is.data.frame(q_table)) {
    cli::cli_abort('`q_table` provided is not a data frame.')
  }

  if (!is.character(fig_levels) || length(fig_levels) == 0) {
    cli::cli_abort("`fig_levels` needs to be a none empty vector of characters")
  }

  #Fig constants=================================================
  years_included <- q_table %>%
    dplyr::filter(!is.na(proportion)) %>%
    dplyr::distinct(year) %>%
    dplyr::pull(year) 

  x_breaks <- if (length(years_included) <= 5) {
    years_included
  } else {
    years_included[round(seq(1, length(years_included), length.out = 4))]
  }

  n_response <- dplyr::n_distinct(q_table$response)
  table_length <- n_response*2 + 3

  #set GOV.UK palette
  DEFRAcolours <- c(unname(afcharts::af_colour_palettes$main6),
                    "#FFDD00",
                    "#77BC1F",
                    "#D9262E",
                    "#FF9E16",
                    "#D51067",
                    "#6D3075")

  #if series == 2, then use blue and orange from palette only (as per AF guidance)
  if(n_response == 2) {
    DEFRAcolours <- DEFRAcolours[c(1,4)]
  }

  #Extra width if needed
  extra_width_scale = 1
  if(n_response > 8) {
    extra_width_scale = 1.4
  } 

  #create factor for plotting
  q_table <- q_table %>%
    dplyr::mutate(response = factor(response, levels = fig_levels))

  #Figure creation================================================
  q_fig <- q_table %>%
    dplyr::filter(!is.na(proportion)) %>%
    ggplot2::ggplot(ggplot2::aes(
      x = year,
      y = proportion,
      colour = response,
      group = response
    )) +
      ggplot2::geom_linerange(
        ggplot2::aes(
          ymin = proportion - ci,
          ymax = proportion + ci
        ),
        alpha = 0.3,
        linewidth = 3
      ) +
      ggplot2::geom_point(
        size = 3.5,
        shape = 18
      ) +
      ggplot2::labs(
        x = "Year",
        y = "Percentage",
        colour = 'Response option'
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent(),
        limits = c(0, NA)
      ) +
      ggplot2::scale_colour_manual(
        values = stats::setNames(DEFRAcolours, fig_levels),
        breaks = fig_levels,
        labels = scales::label_wrap(30),
        drop = FALSE
      ) +
      ggplot2::scale_x_continuous(
        breaks = x_breaks
      ) 
  
    #Facet wrap if greater then 3 response types 
    if (n_response == 4) {
      q_fig <- q_fig + 
        ggplot2::facet_wrap(
          ~response,
          nrow = 2,
          labeller = ggplot2::labeller(response = ggplot2::label_wrap_gen(width = 30))
        ) +
        ggplot2::theme(panel.spacing = grid::unit(1.5, "lines"),
          legend.position = "none")
      
    } else if (n_response > 4) {
      q_fig <- q_fig + 
        ggplot2::facet_wrap(
          ~response,
          nrow = 2,
          labeller = ggplot2::labeller(response = ggplot2::label_wrap_gen(width = 30))
        ) +
        theme(panel.spacing = grid::unit(2, "lines"),
          legend.position = "none")
    }
  
  #Save to a tmp directory before saving to the workbook 
  #Forgive the weird 30*1.5*0.8 weirdness, resulted from manual tweaking of fig dimensions
  ggplot2::ggsave(tmp_fig_dir, q_fig,
    width = 30*1.5*0.8*extra_width_scale, 
    height = table_length*0.75*1.5, 
    units = 'cm')
}


#' @title FPS: Time-series: Update timeseries template
#' @author Asher Goldfeld
#' @description Updates the timeseries workbook from the template loaded in
#'  the main pipeline script. This is used for the FPS publication. This loads in the
#'  data and also creates the figures for each tiemseries. It dynamically fills
#'  each timeseries and sets the formatting. 
#'
#' @param table_list A named list of data frames, where each data frame
#'   corresponds to a table's latest survey results.
#' @param questions A character vector of question identifiers to update (e.g.
#'   "Q17").
#' @param workbook An openxlsx2 workbook. This should the be 
#'  `fps_timeseries_template.xlsx` in the template folder in the pipeline.
#' @param sheet a character vector signifying the sheet name.
#' @param new_question_update A list of named integers. Used for formatting if a
#'   question has changed in a year.
#' @param response_lookup_df Data frame of response types and ordering used. This 
#'   is usually a derrivative of the look up list used for naming the responses.
#'
#' @return A named list of updated time-series data frames, where each data
#'   frame includes both the time-series data and the latest survey data.
#'
#' @details
#' \itemize{
#'   \item Ensure response option names in the `name_responses` script match the column names in the time-series CSV files.
#'   \item Time-series CSV filenames should correspond to the question identifiers (e.g., "Q17_exclNA.csv").
#'   }
#'
#' @export
fps_update_timeseries_template <- function(
  table_list, 
  questions, 
  workbook, 
  sheet,
  new_question_update = NULL,
  response_lookup_df = NULL) {
  
  if (!is.list(table_list)) {
    cli::cli_abort('`table_list` must be a named list of tables')
  }

  if (!is.list(questions) || length(questions) == 0) {
    cli::cli_abort("`questions` must be a non-empty character vector.")
  }
  
  if (!"wbWorkbook" %in% class(workbook)) {
    cli::cli_abort("`workbook` must be a work book from the `openxlsx2` package")
  }

  if (!is.character(sheet) || length(sheet) == 0) {
    cli::cli_abort("`sheet` must be a non-empty character string.")
  }

  if (!is.data.frame(response_lookup_df) && !is.null(response_lookup_df)) {
    cli::cli_abort("`response_lookup_df` must be a data frame")
  }

  if (any(!names(questions) %in% names(table_list))) {
    cli::cli_warn("Some questions in `questions` are not in the named `table_list`.")
  }

   if (!is.null(response_lookup_df) && any(!names(questions) %in% response_lookup_df$question)) {
    cli::cli_warn("Some questions in `questions` are not in `response_lookup_df`.")
  }

  proportion_style <- workbook$get_cell_style(sheet = 'config_sheet', dims = 'B2')
  confidence_interval_style <- workbook$get_cell_style(sheet = 'config_sheet', dims = 'B3')
  col_heading_style <- workbook$get_cell_style(sheet = 'config_sheet', dims = 'B4')
  text_style <- workbook$get_cell_style(sheet = 'config_sheet', dims = 'B5')
  
  for (i in seq_along(questions)) {
    #Set the question
    q <- names(questions[i])
    #Set the row number to insert the table into
    tmp_rownum <- questions[[q]]
    #Set the table of interest
    q_table <- table_list[[q]]

    # Order response options according to the lookup
    if (!is.null(response_lookup_df)) {

      response_order <- response_lookup_df %>%
        dplyr::filter(question == q) %>%
        dplyr::pull(response_names) %>%
        unique()

      if (length(response_order) > 0) {

        # Include any responses missing from the lookup
        response_order <- c(
          response_order,
          setdiff(unique(q_table$response), response_order)
        )

        q_table <- q_table %>%
          dplyr::mutate(
            response = factor(response, levels = response_order)
          ) %>%
          dplyr::arrange(response, year) %>%
          dplyr::mutate(response = as.character(response))

      }
    }

    #Create the wide table for proportion
    prop_wide_table <- q_table %>%
      dplyr::select('Response options' = response, year, proportion) %>%
      tidyr::pivot_wider(
        names_from = year,
        values_from = proportion
      )
    #Create the wide table for CI
    ci_wide_table <- q_table %>%
      dplyr::select('Response options' = response, year, ci) %>%
      tidyr::pivot_wider(
        names_from = year,
        values_from = ci
      ) 
    
    #Create figure 
    fig_levels <- prop_wide_table %>% 
      dplyr::pull(`Response options`)

    fps_create_timeseries_figure(q_table, 
      tmp_fig_dir = here::here(tempdir(), paste0(q, '.png')),
      fig_levels = fig_levels)
    
    # Locate missing cells in the year columns
    na_locations <- which(
      is.na(prop_wide_table[, -1, drop = FALSE]),
      arr.ind = TRUE
    )
    
    number_of_columns <- ncol(prop_wide_table)

    # Section row positions
    proportion_heading_row <- tmp_rownum
    proportion_data_row <- proportion_heading_row + 2 #Needed for the blank row in the template

    ci_blank_row <- proportion_data_row + nrow(prop_wide_table) 
    ci_data_row <- ci_blank_row + 1

    # Write proportion values without column names
    workbook$add_data(
      sheet = sheet,
      x = prop_wide_table,
      start_col = 1,
      start_row = proportion_data_row,
      col_names = FALSE
    )$set_cell_style(
      sheet = sheet,
      dims = openxlsx2::wb_dims(
        rows =  1:(nrow(prop_wide_table)) + proportion_data_row - 1,
        cols = 2:ncol(prop_wide_table)
      ),
      style = proportion_style
    )$add_data(
      sheet = sheet,
      x = c('Proportion of holdings'),
      start_col = ncol(prop_wide_table),
      start_row = proportion_heading_row + 1,
      col_names = FALSE
    )$set_cell_style(
      sheet = sheet,
      dims = openxlsx2::wb_dims(
        cols =  ncol(prop_wide_table),
        rows = proportion_heading_row + 1
      ),
      style = text_style
    )
    
    # Write CI values without column names
    workbook$add_data(
      sheet = sheet,
      x = ci_wide_table,
      start_col = 1,
      start_row = ci_data_row,
      col_names = FALSE
    )$set_cell_style(
      sheet = sheet,
      dims = openxlsx2::wb_dims(
        rows = 1:(nrow(ci_wide_table)) + ci_data_row -1,
        cols = 2:ncol(ci_wide_table)
      ),
      style = confidence_interval_style
    )$add_data(
      sheet = sheet,
      x = c('95% Confidence Intervals'),
      start_col = ncol(ci_wide_table),
      start_row = ci_blank_row,
      col_names = FALSE
    )$set_cell_style(
      sheet = sheet,
      dims = openxlsx2::wb_dims(
        cols =  ncol(ci_wide_table),
        rows = ci_blank_row
      ),
      style = text_style
    )
  

    #Add in the col headers
    workbook$add_data(
      sheet = sheet,
      x = matrix(colnames(prop_wide_table), nrow =1),
      start_col = 1,
      start_row = proportion_heading_row,
      col_names = FALSE
    )$set_cell_style(
      sheet = sheet,
      dims = openxlsx2::wb_dims(
        cols = 2:ncol(prop_wide_table),
        rows = proportion_heading_row
      ),
      style = col_heading_style
    )$add_border( # add outline border
      sheet = sheet,
      dims = openxlsx2::wb_dims(
        cols =  2:ncol(prop_wide_table),
        rows =  1:(2*nrow(prop_wide_table)+3) + proportion_heading_row -1
      ),
      update = TRUE
    )$add_border( # add border between proportion and CI
      sheet = sheet,
      dims = openxlsx2::wb_dims(
        cols =  2:ncol(prop_wide_table),
        rows =  1:(nrow(prop_wide_table)+2) + proportion_heading_row -1
      ),
      update = TRUE
    )

    #Add dotted line if it's a new year
    if (q %in% names(new_question_update)) {
      year <- new_question_update[[q]]
      position <- which(year == as.integer(colnames(prop_wide_table)))

      workbook$add_border(
        sheet = sheet,
        dims = openxlsx2::wb_dims(
          cols =  position,
          rows =  c(
            1:(nrow(prop_wide_table)) + proportion_heading_row +1,
            1:(nrow(ci_wide_table)) + ci_blank_row
          )
        ),
        left_border = "dotted",
        right_border = NULL,
        top_border = NULL, 
        bottom_border = NULL,
        update = TRUE
      )
    }

    #Add [x] for the NA's
    if (nrow(na_locations) > 0) {
      for (i in seq_len(nrow(na_locations))) {

        #Add for proportion data
        workbook$add_data(
          sheet = sheet,
          x = "[x]",
          start_row = proportion_data_row + na_locations[i, "row"] - 1,
          start_col = 1 + na_locations[i, "col"],
          col_names = FALSE
        )

        #Add for CI data
        workbook$add_data(
          sheet = sheet,
          x = "[x]",
          start_row = ci_data_row + na_locations[i, "row"] - 1,
          start_col = 1 + na_locations[i, "col"],
          col_names = FALSE
        )
      }
    }

    #Add figure in
    
    #extra width constant if needed
    extra_width_constant <- 1
    if(length(fig_levels) > 8) {
      extra_width_constant <- 1.4
    }

    workbook$add_image(
      sheet = sheet,
      file = here::here(tempdir(), paste0(q, '.png')),
      dims = openxlsx2::wb_dims(
        cols = ncol(prop_wide_table) + 2,
        rows = proportion_heading_row
      ),
      height = 0.75*(2*nrow(prop_wide_table) + 3),
      width = 24*extra_width_constant,
      units = "cm"
    )

  }

  return(workbook)
}
