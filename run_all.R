# Reproduce the paper from the archived data workbook.
main <- function() {
  script <- sub('^--file=', '', commandArgs(FALSE)[grepl('^--file=', commandArgs(FALSE))][1])
  root <- dirname(normalizePath(script))
  setwd(root)
  packages <- read.csv('requirements.csv',stringsAsFactors=FALSE)$package
  missing <- packages[!vapply(packages, requireNamespace, quietly=TRUE, FUN.VALUE=logical(1))]
  if(length(missing)) stop('Install required R packages: ', paste(missing,collapse=', '))
  book <- file.path(root,'data/p23_paediatric_sound_data.xlsx')
  if(!file.exists(book)) stop('Place p23_paediatric_sound_data.xlsx from Zenodo in data/.')
  work <- Sys.getenv('P23_WORKDIR')
  remove_work <- !nzchar(work)
  if(remove_work) work <- tempfile('p23-reproduction-')
  dir.create(work,recursive=TRUE,showWarnings=FALSE)
  if(remove_work) on.exit(unlink(work,recursive=TRUE),add=TRUE)
  Sys.setenv(P23_RELEASE=root,P23_WORKDIR=normalizePath(work))
  dir.create(file.path(work,'data'),showWarnings=FALSE)
  for(sheet in c('Respondents','Acoustics')) {
    d <- readxl::read_excel(book,sheet=sheet,col_types='text',.name_repair='minimal')
    stopifnot(nrow(d)==if(sheet=='Respondents')219L else 88L)
    target <- if(sheet=='Respondents')'respondents_analysis.csv' else 'acoustic_recordings_analysis.csv'
    readr::write_csv(d,file.path(work,'data',target),na='')
  }
  modules <- readLines('code/modules.txt')
  scripts <- c(file.path('code',modules),'code/build_figures.R','code/build_tables.R')
  for(script in scripts) {
    message('Running ',basename(script))
    log <- file.path(work,paste0(basename(script),'.log'))
    status <- system2(file.path(R.home('bin'),'Rscript'),
                      c(shQuote(file.path(root,'code/run_module.R')),shQuote(script)),stdout=log,stderr=log)
    if(status!=0) {
      cat(readLines(log),sep='\n')
      stop('Failed: ',script)
    }
  }
  stopifnot(length(list.files('output/figures',pattern='[.]png$'))==5L,
            length(list.files('output/tables',pattern='[.]tex$',recursive=TRUE))==32L)
  message('Complete: five figures, three main tables and 29 supplementary tables in output/.')
}
main()
