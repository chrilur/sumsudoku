#Kode for å generere mulige kombinasjoner i sumsudoku

sumsudoku <- function(s,a) {
    res <- list()
    ant_res <- 0
    tall <- 1:9
    teller <- 0
    while (teller < 1000) {
        utvalg <- sample(tall)[1:a]
        utvalg <- sort(utvalg, decreasing = TRUE)
        if(sum(utvalg) == s && !(list(utvalg) %in% res)) {
        ant_res <- ant_res + 1
        res[[ant_res]] <- utvalg
        }
    teller <- teller + 1
    }
    if (length(res) > 0) {
        for (i in 1:length(res)) {
        print(res[[i]])
        }
    } else {
        print("Ingen resultater funnet")
    }
}

sumsudoku(12,3)
