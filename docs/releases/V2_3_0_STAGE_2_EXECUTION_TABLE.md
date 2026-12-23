# Stage 2 execution and disposition table

All 45 original identifiers are retained. The machine-readable
[execution table](stage2/execution-table.json) records each original source,
evidence, independent reproduction, correction, compatibility impact, regression,
exit criterion, owner decision and remaining limitation. Stage1 JSON is historical
and unchanged. Later-stage checks have not been run or waived by this table.

Export/local-lifecycle correction: `2f09e9e`; final provider correction:
`954138c`; final evidence checkpoint: `c730470` (earlier evidence `d8c7b087`
is retained).
See [correctness audit](V2_3_0_STAGE_2_CORRECTNESS_AUDIT.md),
[report](V2_3_0_RELEASE_STAGE_2_REPORT.md) and
[final matrix](evidence/stage2/final2/matrix/manifest.json).

| ID | Original status / stage | Current status | Stage2 evidence / remaining exit |
| --- | --- | --- | --- |
| REL-001 | BLOCKER / 2 | BLOCKER | Native operation/source/backend boundary reviewed and regression-tested; final support scope requires owner acceptance. Financial production NO-GO retained. |
| REL-002 | REQUIRED VERIFICATION / 2 | RESOLVED WITH EVIDENCE | 52/58 shared cases fail before;58/58 pass after;20 deferred-filter lifecycle cases pass;scan ownership audit and existing fault suites pass. |
| REL-003 | REQUIRED VERIFICATION / 2 | RESOLVED WITH EVIDENCE | Actual v2.2.0 demo source compiles and original67-component DFM loads/rewrites on both architectures;legacy/layout/filter/default fixtures pass. Interactive IDE work remains REL-008. |
| REL-004 | REQUIRED VERIFICATION / 2/3 | REQUIRED VERIFICATION | Local compiler36.0/Studio23.0 file29.0.55362.2017 and Win32/Win64 verified;10.3 unverified;marketing12.2 not inferred. Owner support decision and Stage3 verification remain. |
| REL-005 | REQUIRED VERIFICATION / 3 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-006 | REQUIRED VERIFICATION / 3 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-007 | REQUIRED VERIFICATION / 3 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-008 | REQUIRED VERIFICATION / 3 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-009 | REQUIRED VERIFICATION / 3 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-010 | BLOCKER / 4 | BLOCKER | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-011 | REQUIRED VERIFICATION / 4 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-012 | REQUIRED VERIFICATION / 5 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-013 | REQUIRED VERIFICATION / 2/5 | REQUIRED VERIFICATION | Stage2 independent fail-before/value/cell-type/lifecycle/oracle checks complete; repeat against final frozen candidate in Stage5. |
| REL-014 | REQUIRED VERIFICATION / 2/5 | REQUIRED VERIFICATION | 23 actual Firebird cases/0 unavailable per final configuration plus two native DECIMAL38 export captures; final Stage5 replay remains. |
| REL-015 | REQUIRED VERIFICATION / 3/5 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-016 | REQUIRED VERIFICATION / 4/5 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-017 | BLOCKER / 5 | BLOCKER | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-018 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-019 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-020 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-021 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-022 | ACCEPTED LIMITATION / 2 | ACCEPTED LIMITATION | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-023 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-024 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-025 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-026 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-027 | ACCEPTED LIMITATION / 2 | ACCEPTED LIMITATION | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-028 | ACCEPTED LIMITATION / 2 | ACCEPTED LIMITATION | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-029 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-030 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Existing deterministic/typed/failure suites pass;20 new fixed-seed combinations x240 mutations match independent integer/rational full scans. Existing admitted incremental scope retained. |
| REL-031 | RESOLVED WITH EVIDENCE / 3 | RESOLVED WITH EVIDENCE | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-032 | RESOLVED WITH EVIDENCE / 3 | RESOLVED WITH EVIDENCE | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-033 | ACCEPTED LIMITATION / 3 | ACCEPTED LIMITATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-034 | DEFERRED FEATURE / 3 | DEFERRED FEATURE | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-035 | DEFERRED FEATURE / Later | DEFERRED FEATURE | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-036 | DEFERRED FEATURE / Later | DEFERRED FEATURE | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-037 | DEFERRED FEATURE / Later | DEFERRED FEATURE | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-038 | DEFERRED FEATURE / Later | DEFERRED FEATURE | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-039 | RESOLVED WITH EVIDENCE / 2 | RESOLVED WITH EVIDENCE | Earlier ownership/reentry regressions retained;additional pending-edit/export/filter/sort/selection/binding corrections verified. Process stress remains REL-005. |
| REL-040 | REQUIRED VERIFICATION / 5/6 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-041 | REQUIRED VERIFICATION / 2/4 | REQUIRED VERIFICATION | Proposed native/Firebird/SQLite/provider boundary documented;generic BDE/ADO/custom exact claims not admitted. Owner acceptance and Stage4 public wording remain. |
| REL-042 | REQUIRED VERIFICATION / 4/6 | REQUIRED VERIFICATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-043 | ACCEPTED LIMITATION / 2 | ACCEPTED LIMITATION | Existing bounded disposition retained and candidate regressions rerun;see FIN reconciliation and correctness audit. |
| REL-044 | ACCEPTED LIMITATION / 3 | ACCEPTED LIMITATION | Not closed by Stage2;original assigned-stage work and disposition retained. |
| REL-045 | BLOCKER / 2 | RESOLVED WITH EVIDENCE | 237/255 native mismatches before;0/909 after per architecture.18 Calc workbooks:88 mismatches before,0 after. Owner approved high-precision text cells;ordinary values remain numeric. |

REL-002/039 final follow-up at `954138c`: twelve additional SQLite provider/query
editor cases fail before on both architectures;all108 provider fixture cases pass
after correction. Pending provider teardown retains the editor and current SQL
view;see the upgrade draft. Final canonical evidence is in final2,with110 new
cases above the original1445 baseline. The prior2f09e9e matrix remains historical.
