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


  text_EdiDelivery_FBillNo_view = tsui::var_text('text_EdiDelivery_FBillNo_view')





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

      colnames(data) <- c(
        "PI",                    # PI#
        "PO",                    # PO#
        "Item",                  # Item (无特殊字符，保留)
        "Customer_Name",         # Customer name
        "POIssue_Date",          # POIssue Date
        "Loadedup_Notification_No", # Loadedup Notification No.
        "ETA",                   # ETA (无特殊字符，保留)
        "SSCC_Code",             # SSCC code
        "Material_Code",         # material code
        "Material",              # material (无特殊字符，保留)
        "QTY",                   # QTY (无特殊字符，保留)
        "UNIT",                  # UNIT (无特殊字符，保留)
        "Batch_No"               # Batch No.
      )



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


  #查询按钮

  shiny::observeEvent(input$btn_EdiDelivery_view, {

    FDeliveryNoteNumber = text_EdiDelivery_FBillNo_view()


    data = mdlEdiDeliveryPkg::EdiDelivery_view(erp_token = erp_token,FDeliveryNoteNumber =FDeliveryNoteNumber )

    tsui::run_dataTable2(id ='EdiDelivery_resultView' ,data =data )


    tsui::run_download_xlsx(id = 'dl_EdiDelivery',data =data ,filename = '外贸发货明细.xlsx')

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
