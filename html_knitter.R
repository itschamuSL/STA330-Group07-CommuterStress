rmarkdown::render(input = here("R", "data cleaning", "data_cleaning.Rmd"), 
                  output_file = here("output", "html", "data_cleaning.html"))


rmarkdown::render(input = here("R", "descriptive data analysis", "descriptive_analysis.Rmd"), 
                  output_file = here("output", "html", "descriptive_analysis.html"))



rmarkdown::render(input = here("R", "model_building", "final_model_building.Rmd"), 
                  output_file = here("output", "html", "final_model_building.html"))

rmarkdown::render(input = here("R", "model_building", "final_report.Rmd"), 
                  output_file = here("output", "html", "final_report.html"))

Pushed the changes — please review.
Switch to troubleshooting mode.


