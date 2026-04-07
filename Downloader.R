########### Project: Test #########
project <- "https://cloud7.pulsefe.org/v1/projects/2/forms/25121115.svc"  
# workspace_folder <- "D:\All_Project\Year_2024\Oleoscope\spss"  #Workspace Path


dbr <- FALSE                        #If one wishes to write to a MySQL database, make it TRUE
db_table_name <- "aaaa"             #Table name for the database
timezone <- "Asia/Calcutta"         #Timezone
repeate_group_name <- ""            #Name of the repeat group example "loop"  
sort_order <- "numeric"             #variable sort order Example: numeric / character / none                            
username <- "debjit.biswas@softofficepro.com"
password <- "AloAmarAlo@780"


rstudioapi::showDialog("Project Folder", "Open <b>Windows Explorer</b> and navigate to the project folder. <b>Then copy the path to the folder. Once Done click 'OK' to use the path")                                 



workspace_folder <- gsub("\\\\", "/", readClipboard())



########### Function to load/install libraries ############
loadpkg <- function(toLoad){
  for(lib in toLoad){
    if(! lib %in% installed.packages()[,1]) {
      install.packages(lib, repos='http://cran.rstudio.com/')
    }
    suppressMessages( library(lib, character.only=TRUE) )
  }
}

loadpkg(c("dplyr", "ruODK", "stringr", "writexl" , "crayon", "RMySQL", "haven", "tidyverse", "summarytools"))




server <- paste0("https://", strsplit(project, "/", perl=TRUE)[[1]][3],"/") 

########### Function "odk_remove_group_names" with removed group-names  ############
odk_remove_group_names <- function(df_schema, fq_data){
  
  datacols <- colnames(fq_data)
  datacols <- gsub("\\.", "_", datacols)
  datacols <- gsub("-", "_", datacols)
  colnames(fq_data) <- datacols
  
  schemaruodknames <- df_schema$ruodk_name
  for ( x in 1:length(datacols) ) {
    if (!is.na(match(datacols[x],schemaruodknames))) {
      names(fq_data)[names(fq_data) == datacols[x]] <- df_schema$name[match(datacols[x],schemaruodknames)] 
    }
    
  }
  
  schema <- df_schema
  schema$ruodk_name <- schema$name
  list(data = fq_data, scema = schema)
}




########### Multiple Select function ###########

func_pulse_multisplit <- function(multiselectVariable, data, schema){
  
 # multiselectVariable <- multi_select[4]
 # data <- data_o
  
  multisVector <- dplyr::pull(data, multiselectVariable)
  
  ## Title
  
  title_text <- schema$label_english[schema$name == multiselectVariable]
  
  
  ## Options List
  options <- schema$choices_english[schema$ruodk_name == multiselectVariable][[1]]$labels
  values <- schema$choices_english[schema$ruodk_name == multiselectVariable][[1]]$values
  optiondf <- data.frame(values, options)
  
  
  
  optiondf <- optiondf[!duplicated(optiondf$values),]
  optiondf[is.na(optiondf)] <- ""
  
  
  ## Convert to numeric and sort
  if (sort_order == "numeric"){optiondf <- arrange(optiondf, as.numeric(as.character(values)))}
  if (sort_order == "character"){optiondf <- arrange(optiondf, as.character(values))}
  if (sort_order == "no"){optiondf <- optiondf}
  
  options <- optiondf$options
  values <- optiondf$values
  
  #for empty options add position number
  x <- 1
  while (x <= length(options)) {
    if ( nchar( options[x] ) == 0 )  {options[x] <- x}
    x <- x + 1
  }
  #options <- options[!duplicated(options)]
  #values <- values[!duplicated(values)]
  
  
  countOptions <- length(options)
  # options_serial <- c(1:countOptions)
  # names_df <- data.frame(serial = options_serial, Options = options)
  
  
  
  
  ## Row Build
  
  multiselectDF <- data.frame(matrix(NA, nrow = 0, ncol = countOptions))
  
  y <- 1
  while (y <= length(multisVector)) {
    cellVector <- unlist(strsplit(as.character(multisVector[y]), split=" "))
    
    ## Column Build
    rowVector <- NULL
    n <- 1
    while (n <= countOptions) {
      rowVector <- append(rowVector, (values[n]  %in% cellVector))
      n = n + 1
    }
    
    ## Vector to DF
    multiselectDF <- rbind(multiselectDF, rowVector)
    y = y + 1
  }
  ## name the columns 
  multiselectDFname <- multiselectDF
  colnames(multiselectDF) <- values
  # colnames(multiselectDF) <- c(1:countOptions)
  colnames(multiselectDFname) <- paste(options, sep = " ", collapse = NULL)
  
  figs <- list()
  tabls <- list()
  ## Create visuals
  i <- 1
  while (i <= countOptions) {
    truename <- paste0("true_c_",i)
    falsename <- paste0("false_c_",i)
    
    colvector <- multiselectDF[,i]
    truevalue <- length(which(colvector == "TRUE"))
    falsevalue <- length(which(colvector == "FALSE"))
    
    labels = c("Yes", "No")
    values = c(truevalue, falsevalue)
    tabl <- data.frame(labels, values)
    colnames(tabl) <- c("","Count")
    
    tabls[[i]] <- tabl
    i = i + 1
  }
  ## y <- list("raw" = multiselectDF, "raw_named" = multiselectDFname, "options" = options, "tables" = tabls, "title" = title_text)
  
  ## Return list
  list("raw" = multiselectDF, "raw_named" = multiselectDFname, "options" = options, "tables" = tabls, "title" = title_text)
}




########### Function strip HTML ########
cleanHTML <- function(htmlString) {
  t <- gsub("<.*?>", "", htmlString)
  t <- iconv(t, from = 'UTF-8', to = 'ASCII//TRANSLIT')
  t = gsub('([\\$\\{])+([a-zA-Z0-9_]{1,1000})+([\\}])', '', t, ignore.case = TRUE, perl = TRUE) ## remove variable names
  t <- gsub("[\r\n]", " ", t)
  t <- gsub("'", "", t)
  t <- gsub("\\**", "", t)
  t <- gsub("=", " equal to ", t)
  t <- str_squish(t)
  t <- str_to_title(t, locale = "en")
  t <- str_trunc(t, 200, side = c("center"), ellipsis = "...")
  t <- gsub("\\s+"," ",t)
  if ( any(sapply(t, is.null)) | any(sapply(t, is.na))  ) {t <- str_replace_all(htmlString , "[^[:alnum:][:space:]]", "_")}
  return(t)
}




####################################################### BEGIN SET 1 ####################################

# Set project
project <- project

ru_setup(url = server, 
         un = username, 
         pw = password, 
         svc = project,
         tz = timezone)

# File attachment download location
loc <- fs::path("media")



## Get schema 
df_schema <- ruODK::form_schema_ext()

######## Get data
se <- submission_export(
  local_dir = here::here(),
  overwrite = TRUE,
  media = FALSE,
  repeats = TRUE,
  pid = get_default_pid(),
  fid = get_default_fid(),
  url = get_default_url(),
  un = get_default_un(),
  pw = get_default_pw(),
  pp = get_default_pp(),
  retries = get_retries(),
  odkc_version = get_default_odkc_version(),
  verbose = get_ru_verbose()
)

unziplist <- unzip(se)
unziplistcsv <- unziplist[grepl("^.*\\.csv", unziplist)]


## repeate_group_name is the  group name for loop in the Q're

unziplistcsvloop <- ""

if (length(unziplistcsv) > 1) {
  unziplistcsvloop <- unziplistcsv[-1]
  unziplistcsvloop <- str_split(unziplistcsvloop, "-", n = Inf, simplify = TRUE)[,2]
  repeate_group_name <- str_split(unziplistcsvloop, ".csv", n = Inf, simplify = TRUE)[,1]
}


# Main data table
fq_data <- read.csv(unziplistcsv[1], encoding='utf-8')


if (repeate_group_name[1] != ""){
  for ( x in 1:length(repeate_group_name) ){
    tempdf <- read.csv(unziplistcsv[x+1], encoding='utf-8')
    assign(paste0("fq_data","_",repeate_group_name[x],"_1"), tempdf)
    rm(tempdf)
    
  }
  
  repeate_df_names <- paste0("fq_data","_",repeate_group_name)
  alldf <- append(repeate_df_names, "fq_data", 0)
} else {
  alldf <- "fq_data"
}

# Remove zip
file.remove(se)
file.remove(unziplistcsv)
####################################################### END SET 1 ####################################





###### Process schema df ########

schema_temp <- df_schema

#### Find if scema has diplicate variables ###
stringvars_schema <- df_schema %>% filter(type == "string")
if (length(stringvars_schema$name) != length(unique(stringvars_schema$name))) {
  cat(red("####### Schema has duplicate Note Names #######
          \nDon't process this dataset! You are likely to encounter wrong Labels or Errors\nDon't process this dataset! You are likely to encounter wrong Labels or Errors\nDon't process this dataset! You are likely to encounter wrong Labels or Errors"))
}


###### 
s <- subset(schema_temp, select=c("type", "ruodk_name" , "label_english", "choices_english", "name"))

##### loop to fill up label where unavailable in SCHEMA
x <- 1
while (x <= nrow(s)) {
  row <- s[x,]
  col1 <- row[1,1]
  col2 <- row[1,2]
  col3 <- row[1,3]
  col4 <- row[1,4]
  col5 <- row[1,5]
  #if (col4 == "NULL") {col4[,1] <- "--"}
  
  
  if ( !is.na(col1) ) {
    ## do
    if ( is.na(col3) ){
      if ( grepl('d_', col5) ) {  ## Here geos the process for d_
        c2 <- gsub("d_", "", col5)
        c2index <- match(c2, s$name)
        if ( !is.na(c2index) ) {
          col3 <- s$label_english[c2index]
          col4 <- s$choices_english[c2index]
          if ((col4 == "NULL") | is.na(col4)){
            # s[x,4] <- col4
          } else { 
            col4a <- col4[[1]]$values
            col4b <- col4[[1]]$labels
            s[x,4] <- list(list(list(
              values = col4a,
              labels = col4b)))
          }
        } 
        else {     ## No index found
          col3 <- col2    
          col4 <- col4}
      } 
      else {col3 <- col5}
    } 
    if ( grepl('meta', col3) ) {col3 <- col5}
  } else {
    ## skip
  }
  
  s[x,1] <- col1
  s[x,2] <- col2
  s[x,3] <- col3
  
  x <- x + 1
}
rm(col1,col2,col4, col3, col5, row)

schema_temp$label_english <- s$label_english
schema_temp$choices_english <- s$choices_english

schema <- schema_temp
rm(schema_temp, s, stringvars_schema)

schema$ruodk_name <- schema$name
schema$choices <- schema$choices_english


write_xlsx(schema, path = paste0(workspace_folder,"/", "schema_test.xlsx")) ## 

# finding single select and multiselect questions
single_select <- ""
multi_select <- ""
df_select <- schema[!(str_length(schema$choices_english) < 5),]
if (length(df_select)>0) {        ## select (multi/single) exists
  
  if (length((df_select$selectMultiple)[!is.na((df_select$selectMultiple))]) > 0) {  ## test if Multiselect exists
    multiselect <- df_select[(df_select$selectMultiple == TRUE),]
    singleselect <- df_select %>% anti_join(multiselect)
    multiselect <- multiselect[(!is.na(multiselect$ruodk_name)),]
    
    multi_select <- multiselect$name
  } else {   ## no multiselect only single select
    singleselect <- df_select
  }
  
  single_select <- singleselect$name
  
} else {
  
}

rm(df_select, multiselect, singleselect)



# Filter Rejected Data

data_f <- fq_data
data_x <- fq_data$ReviewState
data_x[is.na(data_x) | data_x == ""] = 'received'
data <- cbind(data_f, review_state = data_x)
datarejected <- data [ data$review_state == 'rejected',]

fq_data <- data [ data$review_state != 'rejected',] ## remove rejected from main df


# Remove rejected from loop DFs
if (repeate_group_name[1] != ""){
  if (nrow(datarejected)>1) {
    if (length(alldf) > 1) {
      for ( x in 1:nrow(datarejected) ) {
        for (i in 1:length(repeate_df_names) ) {
          
          df <- get(repeate_df_names[i])
          
          # find key variables and assign to main and parent key
          if (is.null(df$submissions_id)) { parent_key <-df$PARENT_KEY } else {parent_key <- df$submissions_id }
          if (is.null(datarejected$id)) { main_key <-datarejected$KEY } else {main_key <- datarejected$id }
          df <- df[ parent_key != main_key[x], ] ## remove rejected ids
          
          # df <- df[ df$submissions_id != datarejected$id[x], ]    ## remove rejected ids
          # df <- df[ df$PARENT_KEY != datarejected$KEY[x], ]  ## remove rejected ids
          assign(repeate_df_names[i], df)
        }
      }
      rm(df,i,x)
    }
  }
}

rm(data_f,data,datarejected,data_x)


########### Start processing ##############

for (i in 1:length(alldf) ) {
  df <- get(alldf[i])
  
  # ## For project HYDROPONICS   
  # if ( i == 2 ){
  #   datacols <- colnames(df)
  #   datacols <- paste0("loop_",datacols)
  #   colnames(df) <- datacols
  # }
  # if ( i == 3 ){
  #   datacols <- colnames(df)
  #   datacols <- paste0("t1_loop2_",datacols)
  #   colnames(df) <- datacols
  # }
  # Remove group names data + schema
  t <- odk_remove_group_names(df_schema, df)  ## remove group names
  data_o <- t$data
  
  ## Find duplicate fieldnames and make unique

  k <- 1

  cnames <- data.frame(colnames(data_o))
  dups <- cnames[duplicated(cnames$colnames.data_o),]

  while (length(dups) > 0) {
    d <- 1
    while (d <= length(dups) ) {
      cnameindex <- match(dups[d], colnames(data_o))
      ## rename duplicate field in data
      colnames(data_o)[cnameindex] = paste0(dups[d],".","dup_",k)
      ## Correct dupename in schema too
      schema$name[match(dups[d], schema$name)] <- paste0(dups[d],".","dup_",k)
      schema$ruodk_name[match(dups[d], schema$name)] <- paste0(dups[d],".","dup_",k)
      d <- d + 1
    }
    cnames <- data.frame(colnames(data_o))
    dups <- cnames[duplicated(cnames$colnames.data_o),]
    
    k <- k + 1
  }

  
  df <- data_o
  
  assign(alldf[i], df)
}
rm(t,df,cnames,dups,data_o)

# Decide if multi_select is not empty

if (length(multi_select)>1) {multi_select_status <- 1} else {
  if (multi_select == "") {multi_select_status <- 0} else {multi_select_status <- 1}
}
 

# Process to break multisplit variables if available in the dataframe
if (multi_select_status == 1){
  for (i in 1:length(alldf) ) {
    
    data_o <- get(alldf[i])
    
    
    x <- 1
    while (x <= length(multi_select)) {
      if (!is.na(match(multi_select[x],colnames(data_o)))){    ## test if the variable is in the dataframe
        y <- func_pulse_multisplit(multi_select[x], data_o, schema)
        z <- y$raw
        z[z=="TRUE"]<- 1
        z[z=="FALSE"]<- 0
        st <- paste0(multi_select[x],"/",names(z), sep="")   ##
        colnames(z) <- st
        indexvar <- which(colnames(data_o) == multi_select[x])
        lefttable <- data_o[1:indexvar]
        righttable <- data_o[(indexvar+1):ncol(data_o)]
        data_o <- cbind(lefttable,z,righttable)
      }
      x = x + 1
    }
    assign(alldf[i], data_o)
    rm(data_o,y,z,st,indexvar)
  }
}




########### Prepare CSV output with labels as values +  Add Variable Names to col heads #######

for (i in 1:length(alldf) ) {
  data_o <- get(alldf[i])
  
  
  # Data frame for labeled values and variables dala_OL
  data_OL <- data_o
  varlabels <-cleanHTML( schema$label_english )  
  varnames <- schema$ruodk_name
  
  ## replace NA by 0 in varlabels vector
  varlabels[is.na(varlabels)] <- 0
  

  
  # Multiselect - add option text in column head
  if (multi_select_status == 1) {
    x <- 1
    while (x <= length(multi_select)) {
      s <- schema %>% filter(ruodk_name == multi_select[x])
      sx <- s$choices_english
      sxv <- sx[[1]]$values
      sxl <- sx[[1]]$labels
      
      ## Sort Options
      
      optiondf <- data.frame(sxv, sxl)
      
      optiondf <- optiondf[!duplicated(optiondf$sxv),]
      
      
      ## Convert to numeric and sort
      if (sort_order == "numeric"){optiondf <- arrange(optiondf, as.numeric(as.character(sxv)))}
      if (sort_order == "character"){optiondf <- arrange(optiondf, as.character(sxv))}
      if (sort_order == "no"){optiondf <- optiondf}
      
      sxl <- optiondf$sxl
      sxl[is.na(sxl)] <- ""
      sxv <- optiondf$sxv
      
      
      ############
      
      y <- 1
      while (y <= length(sxv)) {
        num <- which(colnames(data_OL) == paste0(multi_select[x],"/",sxv[y])) ## find index of the column main var
        numd <- which(colnames(data_OL) == paste0("D_", multi_select[x], "_",sxv[y])) ## find index of the column if d_ var exists
        
        if (sxl[y] == "") {  ## No label found
          colnames(data_OL)[num] <- paste0(multi_select[x],"/",sxv[y]) ##
          if (length(numd)>0){colnames(data_OL)[numd] <- paste0("D_",multi_select[x],"/",sxv[y])} ## name the d_ column
        } else {  ## label found
          colnames(data_OL)[num] <- paste0(multi_select[x],"/",sxl[y]) ##
          if (length(numd)>0){colnames(data_OL)[numd] <- paste0("D_",multi_select[x],"/",sxl[y])} ## name the d_ column
        }
        
        # print(paste("X Loop: ",x, " | Y loop: ", y))
        y = y + 1
        
      }
      x = x + 1
    }
  }
  
  
  
  # Single select option text on data_OL
  
  x <- 1
  while (x <= length(single_select)) {
    
    if (!is.na(match(single_select[x],colnames(data_OL)))) {
      s <- schema %>% filter(ruodk_name == single_select[x])
      sx <- s$choices_english
      
      
      sxv <- sx[[1]]$values
      sxl <- sx[[1]]$labels
      sxl[is.na(sxl)] <- ""
      
      
      sx <- as.data.frame(cbind(sxv,sxl))
      colnames(sx) <- c("val","label") 
      sx <- sx[!duplicated(sxv), ]
      
      index <- which(colnames(data_o) == single_select[x])
      colvector <- data_OL[index]
      colvector <- data.frame(lapply(colvector, as.character), stringsAsFactors=FALSE)
      
      coln <- colnames(colvector)
      colnames(colvector) <- c("val")
      dft <- left_join(colvector, sx, by="val")
      
      outvec <- dft$label
      data_OL[, index] <- outvec
    }
    
    x = x + 1
  }
  
  ## Name variables as per lables in the data_OL df
  x <- 1
  while (x <= length(varlabels)) {
    if ((varlabels[x]) != 0){names(data_OL)[names(data_OL) == varnames[x]] <- trimws(cleanHTML(varlabels[x]))}
    x = x + 1
  }
  
  
  assign(paste0("data_L_",alldf[i]), data_OL)
  
  
  ############### CLEAR UNNECESSARY VARIABLES
  
  x<-1
  remindex<-""
  while (x <= ncol(data_o)) {
    remindex[x] <- 0
    if (grepl('note', colnames(data_o)[x], ignore.case=TRUE)) {
      remindex[x] <- 1
    }
    if (grepl('calc_', colnames(data_o)[x], ignore.case=TRUE)) {
      remindex[x] <- 1
    }
    x <- x+1
  }
  x <- x-1
  while (x > 0) {
    if (remindex[x]==1){data_o <- subset(data_o, select = -x)}
    if (remindex[x]==1){data_OL <- subset(data_OL, select = -x)}
    x <- x-1
  }
  rm(colvector, data_L_fq_data, dft, lefttable, righttable, s, sx, optiondf)  
  ############################
  
  write_xlsx(data_OL, path = paste0(workspace_folder,"/",alldf[i],"_L.xlsx")) ## File with variable and value labels 
  write_xlsx(data_o, path = paste0(workspace_folder,"/",alldf[i],".xlsx")) ## Standard Data Out
}


########### SPSS Script Build ################

for (i in 1:length(alldf) ) {
  data_o <- get(alldf[i])
  
  ######## Remove Calc and Note variables
  x<-1
  remindex<-""
  while (x <= ncol(data_o)) {
    remindex[x] <- 0
    if (grepl('note', colnames(data_o)[x], ignore.case=TRUE)) {
      remindex[x] <- 1
    }
    if (grepl('calc_', colnames(data_o)[x], ignore.case=TRUE)) {
      remindex[x] <- 1
    }
    x <- x+1
  }
  x <- x-1
  while (x > 0) {
    if (remindex[x]==1){data_o <- subset(data_o, select = -x)}
    x <- x-1
  }
  #################
  
  
  
  #### Build SPSS syntax for var labels
  
  varnames <- schema$ruodk_name
  varlables_spss <- cleanHTML(schema$label_english) 
  varlables_spss[is.na(varlables_spss)] <- ""
  df <- data.frame(varnames, varlables_spss)
  
  df <- df %>% 
    mutate(spsslables = ifelse(varlables_spss == "", df$varnames, df$varlables_spss))
  
  spsslables <- df$spsslables
  
  dfspsslables <- data.frame(varname = varnames, lables = spsslables)
  rm(varnames, varlables_spss, df)
  
  outputvars <- colnames(data_o)
  
  outputvars <- data.frame(varname = outputvars)
  
  xtemp <- left_join(outputvars, dfspsslables, by = "varname")
  xtemp <- cbind(spss = "VARIABLE LABELS ", xtemp)
  colnames(xtemp) <- c("spss","varname","lables")
  
  # ## Define variable types 
  # xtemp2 <- schema %>% filter(type == "string")
  # xtemp2 <- xtemp2 %>% mutate(contains = (name %in% single_select) | (name %in% multi_select))
  # xtemp2 <- xtemp2 %>% filter(contains == FALSE)
  # 
  # xtemp2 <- xtemp[2:2]
  # xtemp2 <- cbind(spss = "ALTER TYPE ", xtemp2)
  # xtemp2 <- cbind(xtemp2, type = "(A255).")
  
  ## Replacing multi-select option variable names
  
  veclabels <- xtemp$lables
  
  vecmulti <- colnames(data_o)
  v <- vecmulti  %>% str_subset(pattern = "/") ##
  
  x <- 1
  while (x <= length(v)) {
    strs <- str_split(v[x], "/") ##
    strs <- strs[[1]]
    indexinvecmulti <-  which(vecmulti == paste0(v[x]))
    indexinvecmultid <- which(vecmulti == paste0("d_",gsub("/","_",paste0(v[x]))))
    
    s <- schema %>% filter(ruodk_name == strs[1])
    sx <- s$choices_english
    
    sxv <- sx[[1]]$values
    sxl <- sx[[1]]$labels
    
    indexsxv <-  which(sxv == strs[2])
    
    veclabels[indexinvecmulti] <- paste0(gsub("/",".",v[x]), " ", sxl[as.integer(indexsxv)]) 
    veclabels[indexinvecmultid] <- paste0(gsub("/",".",v[x]), " ", sxl[as.integer(indexsxv)]) ## for d_ section
    
    
    x = x + 1
  }
  
  xtemp <- cbind(xtemp[1:2], veclabels)
  
  # Write SPSS Syntax File VARIABLE LABELS
  
  text <- paste0(xtemp$spss, gsub("/",".",xtemp$varname), " '", xtemp$veclabels,  "'.")
  cat(text, file = paste0(workspace_folder,"/", alldf[i], "_spss_syntax.sps"), sep = "\n")
  
  
  # #####################
  # text3 <- paste0(xtemp2$spss, gsub("/",".",xtemp2$varname), " ", xtemp2$type)
  # cat("\n", file = paste0(workspace_folder,"/", alldf[i], "_spss_syntax.sps"), sep = "\n", append=TRUE)
  # cat(text3, file = paste0(workspace_folder,"/", alldf[i], "_spss_syntax.sps"), sep = "\n", append=TRUE)
  
  # Append SPSS Syntax File VALUE LABELS
  
  t <- ""
  
  x <- 1
  
  while (x <= length(single_select)) {
    s <- schema %>% filter(ruodk_name == single_select[x])
    sx <- s$choices_english
    sxv <- sx[[1]]$values
    sxl <- sx[[1]]$labels
    sxl <- cleanHTML(sxl)
    #sxl <- str_replace_all(sxl, "[^[:alnum:]]", "_")
    
    ## check if any option string is NA ## do if NA
    if (any(sapply(sxl, is.na)) | any(sapply(sxl, is.null)) | ("NA" %in% sxl)) {
      sxl <- str_replace_all(sxl, "[^[:alnum:]]", "_")
    }
    
    t1 <- paste0("VALUE LABELS ",single_select[x])
    t2 <- paste0("\t", sxv, " '", sxl, "'", collapse = "\n" )
    text2 <- paste0(t1, "\n", t2, sep = "\n" )
    
    cat("\n", file = paste0(workspace_folder,"/", alldf[i], "_spss_syntax.sps"), sep = "\n", append=TRUE)
    cat(text2, file = paste0(workspace_folder,"/", alldf[i], "_spss_syntax.sps"), append=TRUE)
    cat(". \n",  file = paste0(workspace_folder,"/", alldf[i], "_spss_syntax.sps"), append=TRUE)
    
    x = x + 1
  }
  
  ## SPSS Data-Frame | Align variable names with syntax (replace / with . for var names in)
  
  data_spss <- data_o
  names <- colnames(data_spss)
  names <- gsub("/",".",names)
  colnames(data_spss) <- names
  
  ## Write data files
  write_xlsx(data_spss, path = paste0(workspace_folder,"/", alldf[i], "_spss_data.xlsx")) ## File for SPSS importing
  
}

rm(dfspsslables, outputvars, s, sx, xtemp)
#subset(databasewrite,  select = c(todaydate, store_size))




