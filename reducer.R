con <- file("stdin", "r")
current <- NULL
count <- 0

while(TRUE) {
  line <- readLines(con, n = 1, warn = FALSE)
  if(length(line) == 0) break
  
  parts <- strsplit(line, "\t")[[1]]
  word <- parts[1]
  value <- as.numeric(parts[2])
  
  if(!is.null(current) && word != current){
    cat(current, "\t", count, "\n")
    count <- value
  } else {
    count <- count + value
  }
  
  current <- word
}

if(!is.null(current))
  cat(current, "\t", count, "\n")

close(con)
