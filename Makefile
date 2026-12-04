# Reproduce "What gives way to play?" from a fresh clone: `make setup`, then `make`.
# The first manuscript render fits the wellbeing model and its robustness checks (fourteen fits, one at a time, about
# an hour), unless `make models` has downloaded the fits.

OPEN_PLAY_URL    := https://github.com/digital-wellbeing/open-play.git
OPEN_PLAY_TAG    := v1.3.1
OPEN_PLAY_COMMIT := 7e55b04db889bfc2b2b1df5632271bd048dbe602
OPEN_PLAY        := data/open-play
OP_CLEAN         := $(OPEN_PLAY)/data/clean

MODELS_RECORD    := 24820394

.PHONY: all setup data preprocess models manuscript clean

all: manuscript

setup:
	Rscript -e "renv::restore(prompt = FALSE)"
	Rscript -e "cmdstanr::install_cmdstan(version = '2.39.0', overwrite = FALSE)"

data: $(OP_CLEAN)/timeuse.csv.gz

$(OP_CLEAN)/timeuse.csv.gz:
	git clone --depth 1 --branch $(OPEN_PLAY_TAG) $(OPEN_PLAY_URL) $(OPEN_PLAY)
	test "$$(git -C $(OPEN_PLAY) rev-parse HEAD)" = "$(OPEN_PLAY_COMMIT)" || (rm -rf $(OPEN_PLAY); false)

preprocess: output/windows.rds

output/windows.rds: preprocessing.qmd R/helpers.R other-coding.csv $(OP_CLEAN)/timeuse.csv.gz
	quarto render preprocessing.qmd

# The fourteen fits (2 GB) from Zenodo (https://doi.org/10.5281/zenodo.24820394), each checked against models.md5.
models:
	mkdir -p models
	while read -r sum path; do \
	  echo "  $$path"; \
	  curl -sfL -o "$$path" "https://zenodo.org/records/$(MODELS_RECORD)/files/$$(basename $$path)?download=1" || exit 1; \
	done < models.md5
	Rscript -e 'm <- read.table("models.md5", col.names = c("md5", "path")); ok <- unname(tools::md5sum(m$$path)) == m$$md5; if (!all(ok)) stop("checksum mismatch: ", paste(m$$path[!ok], collapse = ", ")); cat("all", nrow(m), "fits verified\n")'

# The manuscript as PDF, Word and HTML in docs/, the site that GitHub Pages serves.
manuscript: output/windows.rds
	quarto render index.qmd

clean:
	rm -rf output models docs/preprocessing.html _freeze .quarto
