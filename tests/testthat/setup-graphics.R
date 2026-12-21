# The VERDICT chart tests draw plots. Send them to a null device so the test
# run does not write tests/testthat/Rplots.pdf.
grDevices::pdf(NULL)
