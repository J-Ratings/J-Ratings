source('scripts/chess/website_io.R')
work<-tempfile('chess_website_io_');dir.create(work)
path<-file.path(work,'test.json');writeLines('{"old":true}',path)
calls<-0L
locked<-function(from,to) {
  calls<<-calls+1L
  stopifnot(isTRUE(jsonlite::fromJSON(path)$old))
  if(calls<3L) return(FALSE)
  file.rename(from,to)
}
chess_write_json_atomic(list(new=TRUE),path,rename_fun=locked,sleep_fun=function(...)NULL)
stopifnot(calls==3L,isTRUE(jsonlite::fromJSON(path)$new))
failure<-tryCatch(chess_write_json_atomic(list(bad=TRUE),path,
  rename_fun=function(...)FALSE,sleep_fun=function(...)NULL),error=function(e)e)
stopifnot(inherits(failure,'error'),isTRUE(jsonlite::fromJSON(path)$new))
write_calls<-0L
busy_writer<-function(...) {
  write_calls<<-write_calls+1L
  if(write_calls==1L) stop('Invalid argument')
  jsonlite::write_json(...)
}
chess_write_json_atomic(list(recovered=TRUE),path,write_fun=busy_writer,sleep_fun=function(...)NULL)
stopifnot(write_calls==2L,isTRUE(jsonlite::fromJSON(path)$recovered))
unlink(work,recursive=TRUE)
cat('PASS: website JSON retries, atomic replacement, and preservation on persistent failure.\n')
