devtools::install_github("AI-Rowan/boundary_logic")

devtools::install_github("AI-Rowan/boundary_logic", 
                         build_vignettes = TRUE, 
                         force = TRUE)

vignette("Boundary_Logic_Pima_diabetes_workflow", package = "boundarylogic")
