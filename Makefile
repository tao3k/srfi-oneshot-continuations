# SPDX-FileCopyrightText: 2026 Guangtao / Gambit/Gerbil Contributors
# SPDX-License-Identifier: MIT

SCHEME = gsi -:search=lib

check:
	$(SCHEME) test-primitives.scm
	$(SCHEME) test-semantics.scm
	$(SCHEME) test-threading.scm

check-native:
	$(SCHEME) test-native-gambit.scm

check-r6rs-syntax:
	$(SCHEME) -e '(for-each (lambda (f) (call-with-input-file f (lambda (p) (read-line p) (let loop () (let ((x (read p))) (if (not (eof-object? x)) (loop))))))) (quote ("lib/srfi/oneshot-continuations.sls" "lib/srfi/oneshot-continuations/conditions.sls" "lib/srfi/oneshot-continuations/primitives.sls" "lib/srfi/oneshot-continuations/continuations.sls" "lib/srfi/oneshot-continuations/inspection.sls"))) (display "[r6rs-syntax] 5/5 .sls libraries parsed cleanly\n")'

bench:
	$(SCHEME) bench-oneshot.scm

.PHONY: check check-native check-r6rs-syntax bench
