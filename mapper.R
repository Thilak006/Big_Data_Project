con <- file("stdin", "r")

while(TRUE) {
  line <- readLines(con, n = 1, warn = FALSE)
  if(length(line) == 0) break
  
  line <- tolower(line)
  line <- gsub("[^a-z ]", " ", line)
  words <- unlist(strsplit(line, "\\s+"))
  words <- words[words != ""]
  
  k <- 2  # 2-word sequence (bigrams)

  if(length(words) >= k) {
    for(i in 1:(length(words)-k+1)) {
      seq <- paste(words[i:(i+k-1)], collapse=" ")
      cat(seq, "\t1\n")
    }
  }
}

close(con)
