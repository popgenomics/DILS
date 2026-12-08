from pathlib import Path
import subprocess
import tempfile
import unittest


SCRIPT = Path(__file__).resolve().parents[1] / "bin" / "model_comp_2pop_allModels.R"
MODELS = (
    "SC_1M_1N", "SC_1M_2N", "SC_2M_1N", "SC_2M_2N",
    "AM_1M_1N", "AM_1M_2N", "AM_2M_1N", "AM_2M_2N",
    "IM_1M_1N", "IM_1M_2N", "IM_2M_1N", "IM_2M_2N", "SI_1N", "SI_2N",
)
PATHS = (
    ("migration", "SC", "Mhetero", "Nhomo", "SC_2M_1N"),
    ("isolation", "AM", "Nhomo", "AM_1M_1N", "AM_1M_1N"),
    ("isolation", "SI", "Nhetero", "SI_2N", "SI_2N"),
)
SFS_COLUMNS = [f"fA{a}_fB{b}" for a in range(3) for b in range(3)]
TAJIMA_COLUMNS = ["DtajA_avg", "DtajA_std", "DtajB_avg", "DtajB_std"]

# Run the production R script through its input loading and filters. Stub only
# the classifier calls so each branch is exercised without stochastic fitting.
AUDIT = """
args <- commandArgs(trailingOnly = TRUE)
allocations <- strsplit(args[[2]], ",", fixed = TRUE)[[1]]
stage <- 0L
scope <- new.env()
scope$commandArgs <- function() c(paste0("--file=", args[[1]]), args[-c(1, 2)])
scope$abcrf <- function(formula, data, lda, ...) {
    stopifnot(identical(lda, FALSE))
    list(training = data, model.rf = list(confusion.matrix = table(data$modIndexes)))
}
scope$predict <- function(object, obs, training, ...) {
    stage <<- stage + 1L
    stopifnot(identical(object$training, training),
              identical(names(training)[-1L], names(obs)),
              allocations[[stage]] %in% levels(training$modIndexes))
    raw <- names(obs)[!grepl("^LD[0-9]+$", names(obs))]
    cat("PREDICTORS", stage, paste(raw, collapse = "\t"), sep = "\t")
    cat("\n")
    list(allocation = allocations[[stage]], post.prob = 1, vote = table(training$modIndexes))
}
sys.source(args[[1]], envir = scope)
stopifnot(stage == length(allocations))
"""


def write_table(path, columns, rows):
    path.write_text("\n".join("\t".join(map(str, row)) for row in (columns, *rows)) + "\n")


def audit_comparisons(runner, script, project, allocations, use_sfs, nmin=2, batches=1):
    return subprocess.run(
        ["Rscript", str(runner), str(script), ",".join(allocations),
         f"timeStamp={project.name}", "sub_dir_sim=modelComp", "nameA=A", "nameB=B",
         f"nMin={nmin}", f"nSubdir={batches}", "ncores=1", "ntree=10", f"useSFS={use_sfs}"],
        cwd=project.parent, capture_output=True, text=True, timeout=60,
    )


class ModelComparisonSfsTests(unittest.TestCase):
    def test_sfs_selection_on_every_hierarchical_path(self):
        with tempfile.TemporaryDirectory() as directory:
            work = Path(directory)
            runner = work / "audit.R"
            runner.write_text(AUDIT)
            project = work / "run"
            model_comp = project / "modelComp"
            model_comp.mkdir(parents=True)
            columns = ["dataset", *(f"stat{index}" for index in range(2, 42))]
            columns[23:27] = TAJIMA_COLUMNS
            write_table(project / "ABCstat_global.txt", columns, [[0, 3, 5, *([1] * 38)]])
            write_table(project / "ABCjsfs.txt", SFS_COLUMNS, [[3] * 9])
            for model in MODELS:
                batch = model_comp / f"{model}_0"
                batch.mkdir()
                write_table(batch / "priorfile.txt", ["N1"], [[1000], [2000]])
                write_table(batch / "ABCstat.txt", columns,
                            [[i, i + 1, i + 2, *([1] * 20),
                              i - 1, i + 1, i / 2, i + 2, *([1] * 14)] for i in range(2)])
                sfs_rows = []
                for i in range(2):
                    sfs = dict.fromkeys(SFS_COLUMNS, 1)
                    sfs["fA1_fB1"] += i
                    if model.startswith("AM_"):
                        sfs["fA1_fB2"] += i
                    if model.startswith(("IM_", "SC_")):
                        sfs["fA2_fB1"] += i
                    sfs_rows.append([sfs[name] for name in SFS_COLUMNS])
                write_table(batch / "ABCjsfs.txt", SFS_COLUMNS, sfs_rows)

            for *allocations, best_model in PATHS:
                for use_sfs in (0, 1):
                    with self.subTest(path=allocations[:2], useSFS=use_sfs):
                        result = audit_comparisons(runner, SCRIPT, project, allocations, use_sfs)
                        self.assertEqual(result.returncode, 0, result.stderr)
                        predictors = [line.split("\t")[2:] for line in result.stdout.splitlines()
                                      if line.startswith("PREDICTORS\t")]
                        expected = [["stat2", "stat3", *TAJIMA_COLUMNS] for _ in allocations]
                        if use_sfs:
                            expected[0] += ["fA1_fB1", "fA1_fB2", "fA2_fB1"]
                            for stage in range(1, len(allocations)):
                                expected[stage].append("fA1_fB1")
                                if allocations[0] == "migration":
                                    expected[stage].append("fA2_fB1")
                                elif stage < 3 or allocations[1] == "AM":
                                    expected[stage].append("fA1_fB2")
                        self.assertEqual(predictors, expected)
                        self.assertEqual((model_comp / "best_model.txt").read_text().strip(), best_model)
                        self.assertTrue((project / "sfs_plot.pdf").is_file())
