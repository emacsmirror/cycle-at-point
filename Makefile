# SPDX-License-Identifier: GPL-2.0-or-later

# NOTE: relies on `recomplete` & `with-command-redo` (used by `recomplete`) being present.
test:
	emacs -batch -l ../with-command-redo/with-command-redo.el -l ../recomplete/recomplete.el -l tests/cycle-at-point-tests.el -f ert-run-tests-batch-and-exit
