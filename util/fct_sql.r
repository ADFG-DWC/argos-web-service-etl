
    # R version 4.4.2 (2024-10-31 ucrt)
    
    # functions for managing data on sql server databases

      create_sql_connection <- function(){
        
        rslt <- try( DBI::dbConnect( odbc::odbc(),
                                     Driver = "ODBC Driver 17 for SQL Server",
                                     Server = Sys.getenv("sqlsrvr"), 
                                     database = Sys.getenv("sqldb"),
                                     UID = Sys.getenv("sqlsrvr_usr"),
                                     PWD = Sys.getenv("sqlsrvr_pw"))
        )
 
        # connection status
        if( class(rslt) == "Microsoft SQL Server" ){
          insert_to_log(con = rslt,
                        field_ls = c(process_id=process_name,
                                     process_log_id=process_id,
                                     msg_type = "info",
                                     code = "0",
                                     msg_text = paste0("create_sql_connection: ",
                                                       attributes(rslt)$class[1]))
          )  
        } else { # no logging is possible
          msg = rslt |> as.character()
          # send an email since no logging is possible!
        }
        return(rslt)
      }
      
      close_sql_connection <- function(){
        insert_to_log(con = srvr_con,
                      field_ls = c(process_id=process_name,
                                   process_log_id=process_id,
                                   msg_type = "info",
                                   code = "0",
                                   msg_text = paste0("close_sql_connection: closing..."))
        ) 
        return( DBI::dbDisconnect(conn=srvr_con) )
      }
      
      # pull last attempt
      get_last_pull <- function(con = srvr_con){
        qry <- DBI::dbSendQuery(con, 
                          "SELECT MAX([requested_at]) FROM 
                          [mm_skinner_sandbox].[dbo].[ArgosSoap_payloads] WHERE soapcode = '200' 
                          and errcode NOT IN ('2')" )
        rs <- DBI::dbFetch(qry)
        DBI::dbClearResult(qry)
        return(rs[1,1])
      }  
      
      # last location date
      get_last_locationdate <- function(con = srvr_con){
        qry <- DBI::dbSendQuery(con, 
                           "SELECT max([locationDate]) 
                           FROM [mm_skinner_sandbox].[dbo].[ArgosSoap_data]" )
        rs <- DBI::dbFetch(qry)
        DBI::dbClearResult(qry)
        return(rs[1,1])
      }  
      
  
      # pull last attempt
      get_payloads <- function( con = srvr_con, min_datetime= Sys.time()-(86400*30) ){
        
        dt_txt <- lubridate::with_tz( min_datetime |> format(format="%Y-%m-%d %H:%M:%S") )
        qry <- DBI::dbSendQuery(con, 
                          paste0("SELECT * FROM 
                          [mm_skinner_sandbox].[dbo].[ArgosSoap_payloads] 
                          where request_min_datetime >= '",
                                 min_datetime |> format(format="%Y-%m-%d %H:%M:%S"),
                                 "' order by request_min_datetime")
        )
        rs <- DBI::dbFetch(qry)
        DBI::dbClearResult(qry)
        return(rs)
      }  
      
      
      # get flattened data
      qry_pttdata <- function( con = srvr_con, min_datetime= Sys.time()-(86400*30) ){
        
        dt_txt <- lubridate::with_tz( min_datetime |> format(format="%Y-%m-%d %H:%M:%S") )
        qry <- DBI::dbSendQuery(con, 
                                paste0("SELECT * FROM 
                          [mm_skinner_sandbox].[dbo].[ArgosSoap_data] 
                          where locationDate >= '",
                                       min_datetime |> format(format="%Y-%m-%d %H:%M:%S"),
                                       "' order by locationDate")
        )
        rs <- DBI::dbFetch(qry) |> tibble::as_tibble()
        DBI::dbClearResult(qry)
        return(rs)
      }  
      
      # write flattened data
      insert_to_argosdata <- function( con = srvr_con, dat, tblname ){
        
        # write to database
        rslt <- try( DBI::dbWriteTable(conn = con, name = tblname,
                                  value = dat, append=TRUE) )
        
        # log attempt
        if( class(rslt) != "try-error" )
        insert_to_log(field_ls = c(process_id=process_name,
                                   process_log_id=process_id,
                                   msg_type = "info",
                                   code = "0",
                                   msg_text = paste0("insert_to_argosdata: inserted ",
                                                     nrow(dat)," row(s) to '",tblname,"'"))
        )
        
        return(rslt)
      }  
      
      # write entry to etl log table
      insert_to_log <- function( con = srvr_con, field_ls  ){

        newdat <- tibble::as_tibble_row(field_ls) |>
          dplyr::mutate(datetime_utc = lubridate::with_tz(Sys.time(),tz="UTC"))
        
        rslt <- DBI::dbWriteTable(conn = con, name = "ETLlogs",
                                  value = newdat, 
                                  append=TRUE, overwrite=FALSE )
        return(rslt)
      }  
      
     

      