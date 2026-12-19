# The file dialogs remember their last folder in the user's config folder
# (app/logic/dialog_memory.R). Tests that pick files through a dialog would
# otherwise write there, so every test run gets a throwaway config folder.

if (!nzchar(Sys.getenv("PHYLOTRACE_CONFIG_DIR")) && is.null(getOption("phylotrace.config_dir"))) {
  options(phylotrace.config_dir = file.path(tempdir(), "phylotrace-config"))
}
