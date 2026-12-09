# Fixture tables: the BC ecozone 9 rows for canfi_species 101, 105, 204 and 1201 (Table 5: their
# genera) of every table the Boudewyn family uses, copied verbatim from the source CSV files
# (NFI Appendix 2 current set and 2007 `_v2` set; merchantabilityParams.csv, sha256 4798147544...).
# Header quirks (leading spaces, canfi_spec, jur/eco, quoted fields) are kept on purpose so that the
# loader's normalisation is exercised. No network: tests write these lines to a temp folder.
fixtureCsv <- list(
  `appendix2_table3.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a,b,volm,count,rmse",
    "BC,9,101,PICE,MAR,,0.5304209791,0.9761058492,402.45365206000002,16,2.2313315507999998",
    "BC,9,105,PICE,GLA,,0.6755711703,0.9145318106,762.47661989000005,533,5.4799412072999996",
    "BC,9,204,PINU,CON,,0.8734178488,0.8858435276,602.98422591999997,409,5.3517145971",
    "BC,9,204,PINU,CON,LAT,0.8734178488,0.8858435276,602.98422591999997,409,5.3517145971",
    "BC,9,1201,POPU,TRE,,0.9492330567,0.8729564501,689.20102503999999,536,5.0689651954999997"
  ),
  `appendix2_table4.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a,b,k,cap,volm,count,rmse",
    "BC,9,101,PICE,MAR,,30.3421114170,-0.8481735050,0.7845537508,9.6656326607,402.45365206000002,9,0.22912534270000001",
    "BC,9,105,PICE,GLA,,57.3861980550,-1.3718783110,1.0789067050,4.9314276416,762.47661989000005,25,0.22665645770000001",
    "BC,9,204,PINU,CON,LAT,18.4905951250,-0.8168861150,0.7447597904,4.2803015243000004,602.98422591999997,21,0.093613515199999997",
    "BC,9,204,PINU,CON,,18.4905951250,-0.8168861150,0.7447597904,4.2803015243000004,602.98422591999997,21,0.093613515199999997",
    "BC,9,1201,POPU,TRE,,40.1050238020,-1.0309468150,0.8297184845,5.6609669897000003,689.20102503999999,27,0.069943085700000004"
  ),
  `appendix2_table6.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a1,a2,a3,b1,b2,b3,c1,c2,c3,count",
    "BC,9,101,PICE,MAR,,-1.0736740000,-0.0001113000,-0.1720169000,-1.3668420000,-0.0006010000,-0.0547481000,-0.7353759000,-0.0004488000,-0.2326027000,16",
    "BC,9,105,PICE,GLA,,-1.9779030000,-0.0004069000,0.0183103000,-0.5624909000,-0.0006567000,-0.2039605000,-0.2357621000,-0.0005384000,-0.3749542000,533",
    "BC,9,204,PINU,CON,,-1.8218750000,-0.0001614000,-0.0595662000,-0.9984587000,-0.0007890000,-0.1769124000,-0.8914505000,-0.0011905000,-0.2790404000,409",
    "BC,9,204,PINU,CON,LAT,-1.8218750000,-0.0001614000,-0.0595662000,-0.9984587000,-0.0007890000,-0.1769124000,-0.8914505000,-0.0011905000,-0.2790404000,409",
    "BC,9,1201,POPU,TRE,,-1.0064560000,-0.0002876000,-0.0675527000,-2.0188320000,-0.0009973000,0.0314381000,-2.1827290000,-0.0008020000,-0.2125665000,536"
  ),
  `appendix2_table7.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,vol_min,vol_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high",
    "BC,9,101,PICE,MAR,,3.0928694189,402.4536520600,0.5682959034,0.1354956489,0.1289550713,0.1672533763,0.7357702976,0.0855107277,0.1059713988,0.0727475759",
    "BC,9,105,PICE,GLA,,2.3185330682,762.4766198900,0.5272825216,0.0755908384,0.1998881617,0.1972384783,0.8018797636,0.0918761285,0.0714371289,0.0348069790",
    "BC,9,204,PINU,CON,,1.5518663450,602.9842259200,0.6058099950,0.0875728803,0.1598653982,0.1467517265,0.8283220405,0.0829615418,0.0610170864,0.0276993313",
    "BC,9,204,PINU,CON,LAT,1.5518663450,602.9842259200,0.6058099950,0.0875728803,0.1598653982,0.1467517265,0.8283220405,0.0829615418,0.0610170864,0.0276993313",
    "BC,9,1201,POPU,TRE,,0.0982862974,689.2010250400,0.6464433154,0.2116564314,0.0903566987,0.0515435545,0.7746634641,0.1492730636,0.0635577223,0.0125057501"
  ),
  `appendix2_table6_tb.csv` = c(
    "juris_id, ecozone,canfi_spec,genus,species,variety,a1,a2,a3,b1,b2,b3,c1,c2,c3,count",
    "BC,9,101,PICE,MAR,,-0.3882573,-0.0015244,-0.2461167,-0.4243181,-0.0010089,-0.2235968,1.925968,-0.0005056,-0.7366694,16",
    "BC,9,105,PICE,GLA,,-1.636758,-0.0001043,-0.0675085,2.238456,0.0014101,-0.8453446,2.78926,0.0012796,-1.057199,533",
    "BC,9,204,PINU,CON,,-1.493238,0.0001484,-0.1416927,1.100567,0.0007515,-0.6671939,0.8622756,-0.0005424,-0.6842791,409",
    "BC,9,204,PINU,CON,LAT,-1.493238,0.0001484,-0.1416927,1.100567,0.0007515,-0.6671939,0.8622756,-0.0005424,-0.6842791,409",
    "BC,9,1201,POPU,TRE,,-0.749571,-0.0002299,-0.1281359,-1.340708,-0.000901,-0.1185534,-1.947569,-0.0018248,-0.2463548,536"
  ),
  `appendix2_table7_tb.csv` = c(
    "juris_id, ecozone,canfi_spec,genus,species,variety,biom_min,biom_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high",
    "BC,9,101,PICE,MAR,,2.5835,256.36599814,0.2971099921,0.1219096975,0.1232452572,0.4577350533,0.7342189845,0.0856166193,0.1068386003,0.0733257958",
    "BC,9,105,PICE,GLA,,8.6259389381,423.33988484,0.3080514612,0.0502132348,0.3214580694,0.3202772346,0.7865416507,0.0972842807,0.0798647943,0.0363092743",
    "BC,9,204,PINU,CON,,0.0371764937,339.34653074,0.3351059902,0.059866624,0.3425070415,0.2625203444,0.8209167687,0.0847600058,0.0646181541,0.0297050714",
    "BC,9,204,PINU,CON,LAT,0.0371764937,339.34653074,0.3351059902,0.059866624,0.3425070415,0.2625203444,0.8209167687,0.0847600058,0.0646181541,0.0297050714",
    "BC,9,1201,POPU,TRE,,5.5989700221,386.39108322,0.6155855995,0.2146949332,0.1211398409,0.0485796264,0.7642666285,0.1537888556,0.0695705439,0.0123739719"
  ),
  `appendix2_table5.csv` = c(
    "\"juris_id\",\"ecozone\",\"canfi_genus\",\"genus\",\"a\",\"b\",\"k\",\"cap\",\"volm\",\"count\",\"rmse\"",
    "BC,9,1,PICE,2.19977,-1.13986,0.994399,1.0229021259,542.7139,18,0.005723",
    "BC,9,2,PINU,4.92796,-1.48570,0.998624,1.0258737982,315.1777,13,0.004868",
    "BC,9,9,POPU,100.00000,-2.15263,0.998571,1.0233627224,562.7311,26,0.001889"
  ),
  `appendix2_table3_v2.csv` = c(
    "jur,ecozone,species,volm,count,a,b,model,rmse",
    "BC,9,101,380,11,0.91381,0.89889,Developed,8",
    "BC,9,105,525,40,0.7947,0.90631,Developed,7.2",
    "BC,9,204,593,95,0.75769,0.93061,Developed,6.5",
    "BC,9,1201,460,90,0.8951,0.92428,Developed,8"
  ),
  `appendix2_table4_v2.csv` = c(
    "jur,ecozone,species,volm,count,a,b,k,cap,model,rmse",
    "BC,9,101,370,8,26.7407,-0.92364,1.16872,6.635,Developed,0.4305",
    "BC,9,105,390,7,5.31717,-0.31625,0,1.692,Developed,0.0931",
    "BC,9,204,350,16,20.94688,-0.91535,0.90123,14.91,Developed,0.2586",
    "BC,9,1201,430,19,26.52754,-0.80597,0.57463,6.701,Developed,0.1717"
  ),
  `appendix2_table6_v2.csv` = c(
    "jur,eco,species,count,a1,a2,a3,b1,b2,b3,c1,c2,c3,r_sw,r_sb,r_br,r_fl",
    "BC,9,101,11,-0.9439,-0.00019,-0.19243,-1.85106,-0.00347,0.14892,-0.80163,-0.00208,-0.15082,0.054,0.014,0.031,0.037",
    "BC,9,105,40,-2.13858,-0.00063,0.06846,0.84377,-0.00058,-0.44448,0.3068,-0.00061,-0.44932,0.064,0.021,0.059,0.027",
    "BC,9,204,95,-1.60642,-0.00003,-0.1205,-0.99092,-0.00035,-0.25162,-1.0307,-0.00046,-0.29694,0.054,0.013,0.042,0.02",
    "BC,9,1201,90,-1.05369,-0.00006,-0.06603,-1.71356,-0.00051,-0.06187,-2.45381,-0.00258,-0.08284,0.04,0.019,0.04,0.018"
  ),
  `appendix2_table7_v2.csv` = c(
    "jur,ecozone,species,vol_min,vol_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high,model",
    "BC,9,101,2,380,0.553,0.148,0.115,0.184,0.769,0.089,0.078,0.064,Developed",
    "BC,9,105,8,525,0.433,0.06,0.321,0.186,0.773,0.1,0.082,0.045,Developed",
    "BC,9,204,1,593,0.618,0.101,0.149,0.132,0.839,0.077,0.051,0.034,Developed",
    "BC,9,1201,1,460,0.647,0.201,0.105,0.048,0.747,0.169,0.073,0.012,Developed"
  ),
  `appendix2_table5_v2.csv` = c(
    "jur,ecozone,genus,volm,count,a,b,k,cap,model,rmse",
    "BC,9,1,,,100,-2.53701,0.99954,1.043,S(12-1),",
    "BC,9,2,,,3.98935,-1.49181,0.99799,1.034,S(12-2),",
    "BC,9,9,,,100,-2.24387,0.99994,1.03,S(12-9),"
  ),
  `merchantabilityParams.csv` = c(
    "id,juris_id,ecozone,canfi_species,genus,species,variety,a,b,k,cap,rmse",
    "264,BC,9,101,PICE,MAR,\"\",0.0118674697224471,31.8207667068197,1,0.103459342508013,0.0109465243008687",
    "267,BC,9,105,PICE,GLA,\"\",0.036572698297781,18.4040721505151,0.901750408881067,0.202781034758436,0.0201545380900991",
    "274,BC,9,204,PINU,CON,LAT,0.0204487174457325,20.3501731563064,1,0.233628400785045,0.0103738884422659",
    "275,BC,9,204,PINU,CON,\"\",0.0204487174457325,20.3501731563064,1,0.233628400785045,0.0103738884422659",
    "301,BC,9,1201,POPU,TRE,\"\",0.0235007160336878,33.4842741717263,1,0.176648265538287,0.00811410055120172"
  )
)

# Writes the fixture CSV files (all, or those named) to a fresh temporary folder and returns it.
# With `checksums = TRUE` it also writes reproducible's CHECKSUMS.txt, so that prepInputs() finds the
# files already present and does not download.
fixtureDir <- function(files = names(fixtureCsv), checksums = FALSE) {
  d <- tempfile("bvcFixture")
  dir.create(d)
  for (f in files) writeLines(fixtureCsv[[f]], file.path(d, f))
  if (checksums) invisible(reproducible::Checksums(path = d, write = TRUE))
  d
}

.fixtureCache <- new.env()

# The loaded tables object for the fixtures (all three sets), as merchVolumeTables() returns it,
# built from the fixture files without reproducible.
fixtureTables <- function() {
  if (is.null(.fixtureCache$tables)) {
    d <- fixtureDir()
    src <- biomassVolumeConversion:::.tableSources
    paths <- lapply(src, function(files) stats::setNames(file.path(d, files), names(files)))
    .fixtureCache$tables <- biomassVolumeConversion:::.readTableSets(paths)
  }
  .fixtureCache$tables
}

bc9 <- function(canfi_species, AGB = NULL, vol = NULL, age = 100L) {
  x <- data.table::data.table(canfi_species = as.integer(canfi_species), juris_id = "BC", ecozone = 9L)
  if (!is.null(AGB)) { x <- x[rep(1L, length(AGB))]; x[, `:=`(AGB = AGB, age = as.integer(age))] }
  if (!is.null(vol)) { x <- x[rep(1L, length(vol))]; x[, vol := vol] }
  x[]
}

expectNear <- function(object, expected, tol, info = NULL) {
  expect_equal(length(object), length(expected), info = info)
  d <- abs(object - expected)
  expect_true(all(d <= tol), info = paste(c(info, sprintf("got %s, expected %s (tol %g)",
    paste(signif(object, 6), collapse = ", "), paste(expected, collapse = ", "), tol)), collapse = ": "))
}
