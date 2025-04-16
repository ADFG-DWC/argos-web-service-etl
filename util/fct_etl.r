    # R version 4.4.2 (2024-10-31 ucrt)

    # simple function to convert xml to list
    NodeSettoList <- function(.data){
      
      lst <- list()
      for( j in 1:length(.data) ){
        lst[j] <- .data[j] |> xml2::xml_text()  
        names(lst)[j] <- .data[j] |> xml2::xml_name()
      }
      return(lst)
    }

    flatten_payload <- function( xmlData ){
      
      pttNodes <- xmlData |> xml2::read_xml() |> xml2::xml_find_all("platform")
      
      if ( length(pttNodes) > 0 ){
        ndf <- tibble::tibble()
        for( i in 1:length(pttNodes) ){
          
          # save ptt info
          baseinfo <- NodeSettoList(xml2::xml_children(pttNodes[[i]])[1:3]) |> tibble::as_tibble()
          
          # get all pass Nodes
          passNodes <- pttNodes[[i]] |> xml2::xml_find_all("satellitePass")
          
          # decode each pass node
          for( j in 1:length(passNodes) ){
            
            # save passinfo for jth passnode
            passinfo <- NodeSettoList(xml2::xml_children(passNodes[[j]])[1:7]) |> tibble::as_tibble()
            
            locNode <- passNodes[[j]] |> xml2::xml_find_all("location")
            
            if( length( locNode ) > 0 ){
              # save location info (fields 1-5)
              locInfo <- xml2::xml_children( locNode )[1:5] |>
                NodeSettoList() |> tibble::as_tibble()
              
              # save diagnostic info (field 6)
              diagInfo <- xml2::xml_children( locNode )[6] |>
                xml2::xml_children() |> NodeSettoList() |> tibble::as_tibble()
            } else {
              locInfo <- diagInfo <- NULL
            }

            # save all messages as JSON
            msgInfo <- passNodes[[j]] |> xml2::xml_find_all("message") |> 
              xml2::as_list() |> jsonlite::toJSON() |> as.character()
            
            # Convert to a data frame 
            ndf <- dplyr::bind_rows(ndf,
                             dplyr::bind_cols(baseinfo, locInfo, diagInfo, messages=msgInfo) )
          } # j
        } # i
      }
      return(ndf)
    }
  
    
    # flatten and combine payloads returned in table form from sql server
    # 'sql_payloads' must be a table returned by the 'get_payload_data' function 
    flatten_all_payloads <- function( sql_payloads ){
      flat_df <- tibble::tibble()
      for( i in 1:nrow(sql_payloads) ){
        
        flat_df <- dplyr::bind_rows(flat_df,
                                    dplyr::bind_cols( sql_payloads[1,c("GrabID","request_indx","requested_at")],
                                        flatten_payload( xmlData = sql_payloads$payload[i] ) 
                             )
        )
      } # i
      
      return(flat_df)
    }
      
    
  
 