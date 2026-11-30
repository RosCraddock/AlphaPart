context("test-write-csv")

test_that("Check writing input for write.csv.AlphaPart", {
  # Making sure we accept only the right class and one file name!
  expect_error(
    write.csv.AlphaPart(data.frame(x = 1:10)),
    "argument \"file\" is missing, with no default"
  )
  expect_error(
    write.csv.AlphaPart(data.frame(x = 1:10), file = c("a", "b")),
    "'file' argument must be of length one"
  )
  expect_error(
    write.csv.AlphaPart(data.frame(x = 1:10), file = "a"),
    "'x' must be of a 'AlphaPart' class"
  )
})

test_that("Check writing process for write.csv.AlphaPart", {
  # Partition genetic values
  data(AlphaPart.ped)
  res <- AlphaPart(x = AlphaPart.ped, colPath = "country", colBV = "trait1")

  # Write summary on the disk and collect saved file names
  dirT <- tempdir()
  fileName <- file.path(dirT, "AlphaPart")
  retF <- write.csv(x = res, file = fileName)

  # Check content of files
  tmp <- read.csv2(file = retF[1])
  expect_equal(tmp$agv1, res$agv1$agv1)
  expect_equal(tmp$agv1_1, res$agv1$agv1_1)

  # Clean up
  files <- dir(path = dirT, pattern = "AlphaPart*")
  unlink(x = files)
})

test_that("Check writing input for write.csv.summaryAlphaPart", {
  # Making sure we accept only the right class and one file name!
  expect_error(
    write.csv.summaryAlphaPart(data.frame(x = 1:10)),
    "argument \"file\" is missing, with no default"
  )
  expect_error(
    write.csv.summaryAlphaPart(
      data.frame(x = 1:10),
      file = c("a", "b")
    ),
    "'file' argument must be of length one"
  )
  expect_error(
    write.csv.summaryAlphaPart(data.frame(x = 1:10), file = "a"),
    "'x' must be of a 'summaryAlphaPart' class"
  )
})

test_that("Check writing process for write.csv.summaryAlphaPart", {
  # Partition genetic values
  data(AlphaPart.ped)
  res <- AlphaPart(x = AlphaPart.ped, colPath = "country", colBV = c("trait1"))

  # Summarize population by generation (=trend)
  ret <- summary(res, by = "generation")

  # Write summary on the disk and collect saved file names
  dirT <- tempdir()
  fileName <- file.path(dirT, "AlphaPart")
  retF <- write.csv(x = ret, file = fileName)

  # Check content of files
  col <- c("generation", "N", "Sum", "1", "2")
  tmp <- read.csv2(file = retF[1])
  expect_equal(tmp, ret$trait1)

  # Clean up
  files <- dir(path = dirT, pattern = "AlphaPart*")
  unlink(x = files)
})
