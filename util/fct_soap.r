# run getXML SOAP request function
# parameters:
#  usr    = logon username
#  pw     = logon password
#  pttNum = platform ID
#  prgNum = program number
#  DT_Begin = earliest location requested, format: [YYYY-MM-DD]T[HH:MM:SS]
#  DT_End = latest location requested

# Helpful references found on the web
#    http://stackoverflow.com/questions/9003761/simple-curl-failing-from-linux-command-line/11321675#11321675
#    http://ws-argos.clsamerica.com/argosDws/services/DixService?wsdl
#    http://www.argos-system.org/wp-content/uploads/2016/09/r1626_9_argos_webservices-1_7.pdf
#    http://www.stat.wvu.edu/~jharner/courses/stat623/docs/RCurlJSS.pdf


  # R version 4.4.2 (2024-10-31 ucrt)

    # convert to soap datetime text format
    to_soap_datetime_fmt <- function(x){
      format( lubridate::with_tz(x, "UTC"), format = "%Y-%m-%dT%H:%M:%S" )
    }
    
    # load user credentials
    usr <- Sys.getenv("argoscls_usr")
    pw <- Sys.getenv("argoscls_pw")
    prog_num = 7362
    
    # pull last attempt
    get_lastpul <- function(x){
      pt <- Sys.getenv("last_pull_datetime")
      if( pt == "" ){ 
        return( lubridate::with_tz(Sys.time()-(20*86400), tz="UTC") ) 
      } else {
        return( lubridate::as_datetime(pt, tz="UTC") ) 
      }
    }  

    ##### functions to write SOAP context ####
    reach_soap <- function(){
      return( httr2::request("https://ws-argos.clsamerica.com/argosDws/services/DixService") )
    }
    
    head_soap <- function(.data, action ){
      return(
        httr2::req_headers(.data,
                    "Accept" = "text/xml",
                    "Accept" = "multipart/*",
                    "Content-Type" = "application/soap+xml; charset=UTF-8",
                    "SOAPAction" = action)
      )
    }
    
    body_soap <- function(.data, typ="platformListRequest",
                          typ_parms = list() ){

      # can't request both by program and ptt
      if( (is.null(typ_parms$programNumber ) == FALSE &
              is.null(typ_parms$platformId ) == FALSE ) ){
        typ_parms <- typ_parms[ -c(which(names(typ_parms)=="platformId")) ]
      } 
        
      req_txt <- paste0("<soap:Envelope xmlns:soap='http://www.w3.org/2003/05/soap-envelope'
                         xmlns:typ='http://service.dataxmldistribution.argos.cls.fr/types'>",
                       "<soap:Header/><soap:Body>",
                       "<typ:",typ,">",
                       "<typ:username>",usr,"</typ:username>
                        <typ:password>",pw,"</typ:password>")
      
      # remove time periods from params
      if( length(typ_parms) > 0){
        for( i in 1:length(typ_parms) ){
          if( names(typ_parms[i]) == "period" ){
            req_txt <- paste0( req_txt, 
                               paste0("<typ:period>",
                                      "<typ:startDate>",typ_parms[[i]][1],"</typ:startDate>",
                                      "<typ:endDate>",typ_parms[[i]][2],"</typ:endDate>",
                                      "</typ:period>",
                                      "<typ:referenceDate>MODIFICATION_DATE</typ:referenceDate>"
                               ))
          } else {
            req_txt <- paste0( req_txt, "<typ:",names(typ_parms[i]),">",
                               typ_parms[i],
                               "</typ:",names(typ_parms[i]),">" )
          }
        }
      }
      req_txt <- paste0(req_txt,
                        "</typ:",typ,">",
                        "</soap:Body></soap:Envelope>")
      return( httr2::req_body_raw(.data, req_txt) )
    }
  
    # process return from SOAP request
    make_soap <- function( soap_req = req ){
      
      # intialize variables
      srvr_code <- http_code <- NA
      resp_head <- resp_data <- NULL
      
      # send request and get response
      resp <- try( httr2::req_perform( soap_req ), silent = T )
      
      # HTTP 500
      if( class(resp) == "try-error" ){
        http_code <- "500"
        rslt_txt <- as.character(resp)
        
      } else { # not HTTP 500
        http_code <- resp |> httr2::resp_status()
        
        # get header
        resp_head <- resp |> httr2::resp_headers()
        
        # expand envelop
        envlp <- resp |> 
          httr2::resp_body_html(check_type = F) |> 
          rvest::html_element("envelope") |> xml2::xml_text() |> xml2::read_xml()
        
        # data is xml (as text string)
        resp_data <- envlp |> xml2::xml_child("program") |> as.character()

        err_node <- xml2::xml_child(envlp,"errors")
        if( length(err_node) > 0 ){
          srvr_code <- err_node |> xml2::xml_children() |> xml2::xml_attr("code")
          rslt_txt <- err_node |> xml2::xml_text() 
        } else {
          srvr_code <- "0"
          rslt_txt <- "Success!"
        }
      }
      
      # log attempt
      insert_to_log(field_ls = c(process_id=process_name,
                                 process_log_id=process_id,
                                 msg_type = if( srvr_code %in% c("0","4")){"info"}else{"warning"},
                                 code = srvr_code,
                                 msg_text = paste0("make_soap: ",
                                                   rslt_txt))
      )

      return( list(http_code=http_code,
                   srvr_code=srvr_code,
                   message=rslt_txt,
                   hdr=resp_head,
                   data=resp_data ) )
    }

  # getPlatformList SOAP request   
    getPlatformIDs <- function(){
      req <- reach_soap() |>
        head_soap( action = "getPlatformList") |>
        body_soap(typ = "platformListRequest" )
      
      rtn <- make_soap(soap_req = req)

      return( rtn )
    }
    
    
    # Get observations for specific ptt and dates (max = 20000) 
    getObsCustom <- function(DT_Begin, DT_End, prgNum=prog_num, pttNum=284428 ){
      
      # Default to 1 day of data
      if ( missing( DT_Begin ) == T ){
        DT_Begin <- format( with_tz(Sys.time(), "UTC")-86400, format = "%Y-%m-%dT%H:%M:%S" )
      }
      if ( missing( DT_End ) == T ){
        DT_End <- format( with_tz(Sys.time(), "UTC"), format = "%Y-%m-%dT%H:%M:%S" )
      }
      
      req <- reach_soap() |>
        head_soap(action = "getObsXml") |>
        body_soap(typ = "xmlRequest",
                  typ_parms = list("programNumber"=prgNum,
                                   "platformId"=pttNum,
                                   "period" = c(DT_Begin,DT_End),
                                   "displayLocation"="true",
                                   "displayDiagnostic"="true",
                                   "displayMessage"="true",
                                   "displayCollect"="true",
                                   "displaySensor"="true"))
      
      rtn <- make_soap(soap_req = req)
      
      return( rtn  )
      
    }
    
    
    # process level info
    grab_all_by_daterange <- function(req_first=lubridate::with_tz(Sys.time()-(20*86400), tz="UTC"),
                                      req_last=lubridate::with_tz(Sys.time(), tz="UTC"),
                                      compress_type = "none"){

      # adjust request if greater than max of past 20 days
      if( difftime(req_last, req_first, units = "days") |> as.numeric() > 20 ){
        req_first <- req_last - (20*86400)
      }
      req_ls <- list( seq( req_first, req_last, length.out=2 ) )
      ndf <- tibble::tibble() 
      req_attempt <- 1
      while( length(req_ls) > 0 ){
        
        # Grab data from Argos AWS
        rtn <- getObsCustom(DT_Begin = to_soap_datetime_fmt(req_ls[[1]][1]), 
                            DT_End = to_soap_datetime_fmt(req_ls[[1]][2]))

        if( rtn$http_code == "500" ){
          return()
        } else if( rtn$srvr_code == "2" ){
          req_attempt <- req_attempt + 1
          
          # split the interval in two
          nseq <- seq(req_ls[[1]][1], req_ls[[1]][2], length.out = 3)
          req_ls[[length(req_ls)+1]] <- nseq[c(1:2)]
          req_ls[[length(req_ls)+1]] <- nseq[c(2:3)]
          
        } else {
          # log results of pull
          ndf <- dplyr::bind_rows( ndf,
                                   tibble::tibble( request_indx = req_attempt,
                                                   requested_at = Sys.time(),
                                                   request_min_datetime = req_ls[[1]][1],
                                                   request_max_datetime = req_ls[[1]][2],
                                                   request_type = "getObsXml",
                                                   response_header = rtn$hdr |> as.character() |> paste(collapse = "\n"),
                                                   response_size = nchar(rtn$data),
                                                   soapcode = rtn$http_code,
                                                   errcode = rtn$srvr_code,
                                                   errtext = rtn$message,
                                                   #payload_format = "xml",
                                                   payload = rtn$data
                                                   #payload_compress_type = compress_type,
                                                   #payload = base::memCompress( charToRaw(rtn$data), type = compress_type )
                                   ))
          
        }
        req_ls <- req_ls[-c(1)]
        
      } # while ls len > 0
      return(ndf)
    }
  # # getXML SOAP request     
  #   getXML <- function(pastDays=20, prgNum=7362 ){
  # 
  #     req <- req <- reach_soap() |>
  #       head_soap( action = "getXml") |>
  #       body_soap(typ = "xmlRequest",
  #                 typ_parms = list("programNumber"=prgNum,
  #                                  "nbDaysFromNow"=pastDays))
  #     # get response
  #     resp <- httr2::req_perform(req)
  #       
  #     resp_stat <- resp |> httr2::resp_status()
  #     
  #     if(resp_stat=="200"){
  #       resp_header <- resp |> httr2::resp_headers()
  #       
  #       # extract response from body
  #       resp_xml <- resp |> 
  #         httr2::resp_body_html(check_type = F) |> 
  #         rvest::html_element("envelope") |> xml2::xml_text() |> xml2::read_xml()
  #       
  #       if( class( resp_xml |> xml2::xml_child("errors") ) != "xml_missing" ){
  #         # convert response to dataframe
  #         resp_df <- xml_to_dataframe( resp_xml |> xml2::xml_child("program") |> 
  #                                        xml2::xml_children() ) |> data.frame()
  #         
  #       }
  # 
  #     } else {
  #       resp_header <- NULL
  #       resp_df <- NULL
  #       resp_xml <- NULL
  #     }
  #     
  #     return( list(status=resp_stat,
  #                  hdr=resp_header,
  #                  data=resp_df ) )
  # 
  #   }

    # # Get observations for past X days (max = 20000) 
    # getObsbyDays <- function( pastDays=20, prgNum=7362 ){
    # 
    #   req <- reach_soap() |>
    #     head_soap( action = "getObsXml") |>
    #     body_soap(typ = "xmlRequest",
    #               typ_parms = list("programNumber"=prgNum,
    #                                "nbDaysFromNow"=pastDays,
    #                                "displayLocation"="true",
    #                                "displayDiagnostic"="true",
    #                                "displayMessage"="true",
    #                                "displayCollect"="true",
    #                                "displaySensor"="true"))
    # 
    #   rtn <- make_soap(soap_req = req)
    # 
    #   return( rtn )
    #   
    # }

   
    
    
 