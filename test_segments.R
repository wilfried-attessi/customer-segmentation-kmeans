# Run the same clustering and export pipeline on invented categorical responses.
# No workbook is needed for this test.
set.seed(21)
n <- 90
choose <- function(levels) sample(levels,n,replace=TRUE)
raw <- data.frame(Q02=choose(c("One","Two","Three","Five")),
                  Q03=choose(c("Zero","Less than $500","$501 to $1,000")),
                  Q04=choose(c("Never","Sometimes","Usually","Always")),
                  Q05=choose(c("Never used credit card","Less than 20 percent","At least 80 percent")),
                  Q06=choose(c("Decreased somewhat","Stayed about the same","Increased somewhat")))
for (name in c(paste0("Q01_",1:15),paste0("Q07_",1:6))) raw[[name]] <- choose(c("0","selected"))
raw[7,"Q03"] <- NA_character_
raw <- rbind(raw[1,],raw)
raw[1,] <- "Question"
sandbox <- tempfile("cluster-check-")
Sys.setenv(SURVEY_OUTPUT=sandbox,EXPORT_RESPONDENTS="no")
survey_fixture <- raw
source("segmentation.R",local=TRUE)
stopifnot(nrow(work_cc)==89,nrow(final_data)==90,
          is.na(final_data$cluster[7]),ncol(scaled)==7,
          all.equal(sum(segment_size$n),89),
          all(file.exists(file.path(sandbox,c("feature_profiles.csv","pca.png","size.png")))),
          !file.exists(file.path(sandbox,"respondents_clustered.csv")))
cat("PASS: recoding, missing value alignment, clustering and summary-only exports\n")
