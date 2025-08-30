dir <- "C:\\Users\\research projects\\r projects\\NAME"

usethis::create_from_github("sjgknight/NAME_project", dir)

gitignore::gi_write_gitignore(gitignore::gi_fetch_templates("r", "python"), gitignore_file = paste0(dir,".gitignore"))

gitignore::gi_write_gitignore("\n#gdrive files \n*.ini \n\n#data folder\n\ndata\\", gitignore_file = paste0(dir,".gitignore"))

