#' this script required that grobid is run on a docker container (window user)
#' for linux user, the best option is the python module `https://github.com/kermitt2/grobid_client_python`
#' see the installation guide: `https://grobid.readthedocs.io/en/latest/Grobid-docker/` 
#' run the following command in terminal:
#' to pull the image: `docker pull grobid/grobid:0.8.0`
#' to run container: `docker run --rm --gpus all --init --ulimit core=0 -p 8070:8070 grobid/grobid:0.8.0`
#' to run container with a local config yaml file: `
#' `docker run --rm --gpus all --init --ulimit core=0 -p 8080:8070 -p 8081:8071 -v C:\Users\thomd\Documents\MEGA\data\fama_1970_project\text\grobid.yaml:/opt/grobid/grobid-home/config/grobid.yaml:ro  grobid/grobid:0.8.0`
#' on cpu rather than gpu
#' `docker run --rm -p 8080:8070 -p 8081:8071 -v C:\Users\th5858de\MEGA\data\fama_1970_project\text\grobid.yaml:/opt/grobid/grobid-home/config/grobid.yaml:ro  grobid/grobid:0.8.0`


source(here::here("scripts","0_paths_and_packages.R"))


# preparing browser


download_path <- grobid_path %>% str_replace_all("/", "\\\\\\\\") 

#set firefox preferences 

fprof <- makeFirefoxProfile(list(browser.download.dir = download_path,
                                 browser.download.folderList = 2L,
                                 browser.download.manager.showWhenStarting = FALSE,
                                 browser.helperApps.neverAsk.openFile = "xml/pdf",
                                 browser.helperApps.neverAsk.saveToDisk = "xml/pdf"))


remDr <- rsDriver(
  browser = "firefox",
  port = 4444L,
  chromever = NULL,
  extraCapabilities = fprof)

browser <- remDr[["client"]]

# url <- "http://localhost:8070/"
url <- "http://localhost:8080/"
browser$navigate(url)


#' close window
#' `browser$close()`

#' stop server 
#' `remDr$server$stop()`


# select the service 
browser$findElement(using = "css selector", 
                    "#rest")$clickElement()

# select the model 
browser$findElement(using = "css selector", 
                    "#selectedService")$clickElement()

browser$findElement(using = 'xpath', value = "//option[@value='processCitation']")$clickElement()

# browser$findElement(using = 'css selector', value = "#consolidateCitations")$clickElement()

# references 
cairn_ref <- read_xlsx(here(cairn_data_path,"RECO_31-01-2024_références_sortantes.xlsx"))

cairn_ref_unclean <- cairn_ref %>% 
  filter(is.na(DOI)) %>% 
  select(`ID_ARTICLE source`, `Chaîne de la référence`) %>%
  rename(id = `ID_ARTICLE source`,
         reference = `Chaîne de la référence`) 

ref <- cairn_ref_unclean$reference[1]

for (ref in cairn_ref_unclean$reference) {
  
  # put text in cell
  file_input <- browser$findElement(using = "id", "textInputArea")
  file_input$sendKeysToElement(list(ref))
  
  # request
  browser$findElement(using = 'css selector', value = "#submitRequest")$clickElement()
  
  # waiting
  requesting <-
    browser$findElement(using = 'id', value = "requestResult")
  
  repeat {
    Sys.sleep(1)
    text <- requesting$getElementText()[[1]]
    
    if (text != "Requesting server...") {
      browser$findElement(using = 'css selector', value = "#btn_download")$clickElement()
      break
    }
  }
  
  xml <- read_xml(download_path %>% list.files(full.names = TRUE) %>% .[1])
  
}

pre_element <- browser$findElement(using = "id", value = "xmlCode")
span_elements <- pre_element$findChildElements(using = "tag name", value = "span")

# Extract text content from each span element and combine them
xml_content <- sapply(span_elements, function(x) x$getElementText()[[1]])
xml_content <- paste(xml_content, collapse = "")

# Parse the XML content
xml_doc <- read_xml(xml_content)

