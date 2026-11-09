#' extract_validated_community_matrix
#'
#' Extracts a validated community matrix from BirdPipe data and manual validation file
#' @param BirdPipe.data A BirdPipe data object
#' @param manual.validation.file Name of excel file where manual validation results are written (without the .xlsx extension)
#' @param n Number of highest classifications to utilize
#' @param validated Which strings are considered as validated detections
#' @return A community matrix, i.e. sampling events times species matrix
#' @examples
#' BirdPipe.data = load_data(BirdPipe.folder = "BirdPipe_demo_data");
#' extract_validated_community_matrix(BirdPipe.data = BirdPipe.data, manual.validation.file = "detections_validated", n = 1, validated = c("Y","YM"));
#' @importFrom readxl read_xlsx
#' @importFrom readxl excel_sheets
#' @export
extract_validated_community_matrix = function(BirdPipe.data = BirdPipe.data,
                                              manual.validation.file = NULL,
                                              n = 1,
                                              validated = c("Y")){
  sampling_events = levels(BirdPipe.data$recordings$sampling_event)
  for(top.i in 1:n){
    filename = paste0(manual.validation.file,"-",top.i,".xlsx")
    if(top.i==1){
      spp = readxl::excel_sheets(filename)
      Y = matrix(0, nrow=length(sampling_events), ncol=length(spp))
      colnames(Y) = spp
      rownames(Y) = sampling_events
    }
    for(sp in intersect(spp,readxl::excel_sheets(filename))){
      res = readxl::read_xlsx(path = filename, sheet = sp)
      sel = which(res$manual_validation %in% validated)
      Y[res$sampling_event[sel],sp] = 1
    }
  }
  return(Y)
}
