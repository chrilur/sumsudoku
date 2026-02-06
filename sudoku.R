#Sudoku-generator, del 2

#Lager de tre midterste radene
b2 <- matrix(sample(1:9), ncol=3)
b1 <- matrix(sample(1:9), ncol=3)

teller <- 0

while (any(b1[1,] %in% b2[1,]) ||
    any(b1[2,] %in% b2[2,]) ||
    any(b1[3,] %in% b2[3,])) {
        b1 <- matrix(sample(1:9), ncol=3)
        teller <- teller + 1
    }

sudoku <- cbind(b1,b2)

brukt1 <- sudoku[1,]
brukt2 <- sudoku[2,]
brukt3 <- sudoku[3,]
b3_1 <- sample(setdiff(1:9,brukt1))
b3_2 <- sample(setdiff(1:9,brukt2))
b3_3 <- sample(setdiff(1:9,brukt3))

b3 <- unname(rbind(b3_1,b3_2,b3_3))
sudoku <- cbind(sudoku,b3)

#Funksjoner for å lage de resterende radene.
#Må lages i denne rekkefølgen: 3,2,1,7,8,9

##Linje 1
linje1 <- function() {
    k <- sample(1:9)
    teller <- 0
    while (
        k[1] %in% sudoku[,1] ||
        k[1] %in% sudoku[1:2,2:3] ||
        k[2] %in% sudoku[,2] ||
        k[2] %in% sudoku[1:2,c(1,3)] ||
        k[3] %in% sudoku[,3] ||
        k[3] %in% sudoku[1:2,1:2] ||
        k[4] %in% sudoku[,4] ||
        k[4] %in% sudoku[1:2,5:6] ||
        k[5] %in% sudoku[,5] ||
        k[5] %in% sudoku[1:2,c(5,6)] ||
        k[6] %in% sudoku[,6] ||
        k[6] %in% sudoku[1:2,4:5] ||
        k[7] %in% sudoku[,7] ||
        k[7] %in% sudoku[1:2,8:9] ||
        k[8] %in% sudoku[,8] ||
        k[8] %in% sudoku[1:2,c(7,9)] ||
        k[9] %in% sudoku[,9] ||
        k[9] %in% sudoku[1:2,7:8]
        ) {
            k <- sample(1:9)
            teller <- teller + 1
        }
    print(teller)
    return(k)
}

#linje 3 og 7 fra toppen
linje37 <- function() {
    k <- sample(1:9)
    teller <- 0
    while (
        k[1] %in% sudoku[,1] ||
        k[2] %in% sudoku[,2] ||
        k[3] %in% sudoku[,3] ||
        k[4] %in% sudoku[,4] ||
        k[5] %in% sudoku[,5] ||
        k[6] %in% sudoku[,6] ||
        k[7] %in% sudoku[,7] ||
        k[8] %in% sudoku[,8] ||
        k[9] %in% sudoku[,9]
        ) {
            k <- sample(1:9)
            teller <- teller + 1
        }
    print(teller)
    return(k)
}
    
##Linje 2 og 8 fra toppen
linje28 <- function(l) {
    m <- l - 1 
    k <- sample(1:9)
    teller <- 0
    while (
        k[1] %in% sudoku[,1] ||
        k[1] %in% sudoku[m,2:3] ||
        k[2] %in% sudoku[,2] ||
        k[2] %in% sudoku[m,c(1,3)] ||
        k[3] %in% sudoku[,3] ||
        k[3] %in% sudoku[m,1:2] ||
        k[4] %in% sudoku[,4] ||
        k[4] %in% sudoku[m,5:6] ||
        k[5] %in% sudoku[,5] ||
        k[5] %in% sudoku[m,c(4,6)] ||
        k[6] %in% sudoku[,6] ||
        k[6] %in% sudoku[m,4:5] ||
        k[7] %in% sudoku[,7] ||
        k[7] %in% sudoku[m,8:9] ||
        k[8] %in% sudoku[,8] ||
        k[8] %in% sudoku[m,c(7,9)] ||
        k[9] %in% sudoku[,9] ||
        k[9] %in% sudoku[m,7:8]
        ) {
            k <- sample(1:9)
            teller <- teller + 1
        }
    print(teller)
    return(k)
}

a3 <- linje37()
sudoku <- unname(rbind(a3,sudoku))
#sudoku

a2 <- linje28(2)
sudoku <- unname(rbind(a2,sudoku))

a1 <- linje1()
sudoku <- unname(rbind(a1,sudoku))

a7 <- linje37()
sudoku <- unname(rbind(sudoku,a7))

a8 <- linje28(8)
sudoku <- unname(rbind(sudoku,a8))

#Linje 9 tilsvarer tallet som mangler i kolonnene
a9 <- sapply(1:9, function(x) c(setdiff(1:9,sudoku[,x])))
sudoku <- unname(rbind(sudoku,a9))

fasit <- sudoku

fjern_tall <- function(matrise, k) {
  # Finn totale antall elementer i matrisen
  n_total <- length(matrise) - 6
  
  # Sjekk at vi ikke prøver å fjerne mer enn det som finnes
  if (k > n_total) {
    stop(paste0("Tallet kan ikke være større enn ",n_total,"."))
  }
  
  # Trekk k tilfeldige indekser mellom 1 og 81
  indekser_som_skal_fjernes <- sample(1:length(matrise), k)
  
  # Erstatt valgte indekser med en tom streng
  # Merk: Matrisen blir nå en "character"-matrise
  matrise[indekser_som_skal_fjernes] <- ""
  
  return(matrise)
}

sudoku <- fjern_tall(fasit,40)
fasit
