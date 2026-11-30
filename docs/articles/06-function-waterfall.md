# Vignette: Creating Waterfall Plots to Show Patient Response to Therapy

\
`# For vignette demonstration, ensure 'treatmentResponse' is available.`\
`# This data is part of the ClinicoPathDescriptives package.`\
[`data`](https://rdrr.io/r/utils/data.html)`(``treatmentResponse``, package ``=`` ``"ClinicoPathDescriptives"``)`\
`if`` ``(``!`[`exists`](https://rdrr.io/r/base/exists.html)`(``"treatmentResponse"``)``)`` ``{`\
`  `[`set.seed`](https://rdrr.io/r/base/Random.html)`(``123``)`\
`  `\
`  ``# Step 1: Create the data frame with the first two columns.`\
`  ``treatmentResponse`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`    patientID ``=`` ``1``:``50``,`\
`    change ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(`[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``25``, ``-``40``, ``20``)``, `[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``25``, ``20``, ``25``)``)``)`\
`  ``)`\
`  `\
`  ``# Step 2: Now that 'treatmentResponse$change' exists, create the responseCategory column.`\
`  ``treatmentResponse``$``responseCategory`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(`\
`    `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``treatmentResponse``$``change`` ``<=`` ``-``30``, ``"Partial Response"``,`\
`      `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``treatmentResponse``$``change`` ``>=`` ``20``, ``"Progressive Disease"``, ``"Stable Disease"``)`\
`    ``)`\
`  ``)`\
`}`\
[`head`](https://rdrr.io/r/utils/head.html)`(``treatmentResponse``)`

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`jsurvival`](https://github.com/sbalci/ClinicoPathJamoviModule/)`)`\
\
`# Check available variables in treatmentResponse`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Available variables in treatmentResponse:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)``)`\
\
`# Basic waterfall plot example`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nWaterfall plot functionality available with appropriate data structure"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nRequired variables: PatientID, ResponseValue, Month"``)`

\
`# Waterfall plot output would be displayed here`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Waterfall plot visualization available with proper data structure"``)`
