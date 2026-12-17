#Paths for the SAR diet scripts. Sourced by 1_ to 4_; run them from the repo root.
#The source data and outputs live on the SAR EwE UF OneDrive, not in this repo.
#Set SAR_CLIMATE_DIR to point elsewhere (e.g. another user's OneDrive path).

dir.climate <- Sys.getenv('SAR_CLIMATE_DIR',
                          'C:/Users/dchagaris/OneDrive - University of Florida/SAR EwE UF/ClimateModel')
dir.diet <- file.path(dir.climate, 'diet')           #diet workbook and SAR_diet_flat.csv
dir.spp  <- file.path(dir.climate, 'species list')   #MICE species list, Full to Mice, Gentry membership
dir.db   <- file.path(dir.diet, 'SAR_diet_db')       #output tables and fits
dir.lu   <- file.path(getwd(), 'data')               #lookup tables kept in this repo
#WFS-FEM diet repo (prey taxonomy and PreyCorrections.csv), cloned beside SAR-EwE
dir.wfs  <- Sys.getenv('WFS_DIET_DIR', normalizePath(file.path(getwd(), '..', '..', 'WFS-FEM', 'diet'), mustWork = FALSE))

if (!dir.exists(dir.diet)) stop('diet folder not found: ', dir.diet, ' (set SAR_CLIMATE_DIR)')
if (!file.exists(file.path(dir.lu, 'sar_predator_overrides.csv'))) stop('run from the diet repo root')
dir.create(dir.db, showWarnings = FALSE)
