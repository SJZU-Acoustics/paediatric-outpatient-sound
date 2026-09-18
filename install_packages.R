requirements <- read.csv('requirements.csv',stringsAsFactors=FALSE)
missing <- requirements$package[!vapply(requirements$package,requireNamespace,quietly=TRUE,FUN.VALUE=logical(1))]
if(length(missing)) install.packages(missing,repos='https://cloud.r-project.org')
