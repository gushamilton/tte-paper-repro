R ?= Rscript
DELIVERY_DIR ?= ../outputs/final_submission
WORKBOOK := results/supplementary/Supplementary_Tables_ST1-ST5.xlsx

.PHONY: all validate analysis figures tables node-check workbook verify deliver-workbook clean

all: figures workbook

validate:
	$(R) scripts/01_validate_data.R

analysis: validate
	$(R) scripts/00_build_analysis.R

figures: analysis
	@for script in scripts/figures/*.R; do $(R) "$$script" || exit $$?; done

tables: analysis
	@for script in scripts/tables/*.R; do $(R) "$$script" || exit $$?; done

node-check:
	node scripts/check_node_dependencies.mjs

workbook: tables node-check
	node scripts/build_supplementary_workbook.mjs

verify: all
	$(R) scripts/verify_all.R

deliver-workbook:
	test -s "$(WORKBOOK)"
	mkdir -p "$(DELIVERY_DIR)"
	cp "$(WORKBOOK)" "$(DELIVERY_DIR)/Supplementary_Tables_ST1-ST5.xlsx"

clean:
	$(R) scripts/clean_outputs.R
