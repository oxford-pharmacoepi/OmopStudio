library(omock)
library(CDMConnector)

cdm <- mockCdmFromDataset(datasetName = "delphi-100k")

src <- dbSource(con = connection(), writeSchema = "vocabulary_delphi")

cdm <- insertCdmTo(cdm = cdm, to = src)
