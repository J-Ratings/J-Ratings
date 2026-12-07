# A calling handler alerts without swallowing or replacing the original error.
club_with_error_sound <- function(expr,alert=function(){
 if(requireNamespace('beepr',quietly=TRUE))beepr::beep('sword') else cat('\a')
}) {
 withCallingHandlers(force(expr),error=function(e)try(alert(),silent=TRUE))
}
