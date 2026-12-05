# Interactive R and Rscript may expand ~ to different Documents directories.
# Load only this variable from the personal settings; never change other entries.
snooker_api_header <- function(paths=NULL) {
 value<-Sys.getenv('SNOOKER_API_HEADER')
 if(nzchar(value))return(value)
 if(is.null(paths)){
  profile<-Sys.getenv('USERPROFILE');onedrive<-Sys.getenv('OneDrive')
  paths<-c(Sys.getenv('R_ENVIRON_USER'),path.expand('~/.Renviron'),
    if(nzchar(onedrive))file.path(onedrive,'Documents','.Renviron'),
    if(nzchar(profile))file.path(profile,'OneDrive','Documents','.Renviron'),
    if(nzchar(profile))file.path(profile,'Documents','.Renviron'))
 }
 for(path in unique(paths[nzchar(paths)])){
  if(!file.exists(path))next
  lines<-readLines(path,warn=FALSE)
  entry<-grep('^\\s*SNOOKER_API_HEADER\\s*=',lines,value=TRUE)
  if(!length(entry))next
  temporary<-tempfile('snooker_header_',fileext='.Renviron')
  writeLines(entry,temporary,useBytes=TRUE)
  tryCatch(readRenviron(temporary),finally=unlink(temporary))
  value<-Sys.getenv('SNOOKER_API_HEADER')
  if(nzchar(value))return(value)
 }
 ''
}
