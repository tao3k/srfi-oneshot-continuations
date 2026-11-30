# SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
# SPDX-License-Identifier: MIT

SCHEME = gsi -:search=lib

check:
	$(SCHEME) test-primitives.scm
	$(SCHEME) test-semantics.scm
	$(SCHEME) test-threading.scm

.PHONY: check
