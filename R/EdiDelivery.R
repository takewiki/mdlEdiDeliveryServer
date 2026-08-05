#' 处理逻辑
#'
#' @param input 输入
#' @param output 输出
#' @param session 会话
#' @param dms_token 口令
#' @param erp_token 口令
#'
#' @return 返回值
#' @export
#'
#' @examples
#' EdiDeliveryUploadServer()
EdiDeliveryUploadServer <- function(input, output, session, dms_token, erp_token) {

  files_EdiDelivery = tsui::var_file('files_EdiDelivery')

  text_EdiDelivery_FBillNo = tsui::var_text('text_EdiDelivery_FBillNo')

  shiny::observeEvent(input$btn_EdiDelivery_upload, {

    filename=files_EdiDelivery()

    if(filename==''  || is.null(filename)){

      tsui::pop_notice("请先上传文件")

    }else{

      data <- readxl::read_excel(filename,col_types = c("text", "text", "text",
                                                        "text", "date", "text", "date", "text",
                                                        "text", "text", "numeric", "text",
                                                        "text")
      )

      data = as.data.frame(data)
      data = tsdo::na_standard(data)



      tsda::db_writeTable2(token = erp_token,table_name = 'rds_t_edi_DESADV_input',r_object = data,append = TRUE)


      mdlEdiDeliveryPkg::EdiDelivery_upload(erp_token = erp_token)



      tsui::pop_notice("上传成功")


    }

  })




  #删除按钮

  shiny::observeEvent(input$btn_EdiDelivery_delete, {

    FDeliveryNoteNumber = text_EdiDelivery_FBillNo()


    data = mdlEdiDeliveryPkg::EdiDelivery_delete(erp_token = erp_token,FDeliveryNoteNumber =FDeliveryNoteNumber )

    msg = as.character(data)


    tsui::pop_notice(msg)








  })




}








#' 处理逻辑
#'
#' @param input 输入
#' @param output 输出
#' @param session 会话
#' @param erp_token 口令
#'
#' @return 返回值
#' @export
#'
#' @examples
#' EdiDeliveryServer()
EdiDeliveryServer <- function(input, output, session, dms_token, erp_token) {
  EdiDeliveryUploadServer(input = input, output = output, session = session, dms_token = dms_token, erp_token = erp_token)


}
