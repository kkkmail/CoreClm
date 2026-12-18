export const meta = {
  name: 'proposal-review',
  description: 'Independent adversarial review of the encoding-evolution model proposal before it is published',
  phases: [{ title: 'Review', detail: 'four reviewers, each with a different lens' }],
}
const DOC = 'C:/GitHub/CoreClm/specs/0047/.artifacts/002-draft.md'
const COMMON = `You are reviewing a written model proposal before it goes to its reader, the owner of this repository, a physicist and F# developer who asked for it. Read the whole draft: ${DOC}. The request it answers is C:/GitHub/CoreClm/specs/0047/.manual/001-task.txt. The reader later added: the first 12-slot case is 12^1 = 12 (the soup); length can only grow 1 -> 2 -> 3 -> 4, so before 3^4 (the most compact) evolution must pass length 3, and going to 4 makes the reading machinery more complicated, so the copier must be substantially improved.
Text between double at-signs (@@SUMMARY@@, @@RESULTS@@, @@HAND@@) is pending simulation output; do not report it as missing.
Your job is to find statements that are WRONG, overstated, inconsistent with each other, or not backed by what they cite. Try to refute; do not praise, and do not report style preferences. Report only what you verified, with the evidence. If something is right after checking, leave it out. Quote the exact draft text so it can be found.
Constraints: several long simulations are running on this machine, so do not start anything heavy (nothing over a few seconds of one core). Do not modify or create any file in the repository. Do not touch running processes. Put nothing about the user or project in any web request.`
const SCHEMA = {
  type: 'object',
  properties: {
    issues: { type: 'array', items: { type: 'object', properties: {
      quote: { type: 'string', description: 'exact text from the draft' },
      problem: { type: 'string' }, evidence: { type: 'string', description: 'what you checked and what it showed' },
      fix: { type: 'string', description: 'replacement wording or the correct value' },
      severity: { type: 'string', enum: ['wrong', 'overstated', 'unclear'] } }, required: ['quote', 'problem', 'evidence', 'fix', 'severity'] } },
    checked: { type: 'array', items: { type: 'string' }, description: 'claims you verified and found right, one line each' },
  }, required: ['issues', 'checked'] }
const LENSES = [
  { key: 'maths', prompt: `Lens: mathematics. Re-derive every formula and number in sections 2, 4, 5 and 6 yourself. Section 5 must match the implementation in C:/GitHub/CoreClm/specs/0047/.manual/tools/engine4.py (functions h, err, wfold, phi, bind, limit, R_of, build), including what is kept when the code changes, and section 2 must match EeInfIntModel.fs, Kernel.fs and PoissonTestData.fs under C:/GitHub/CoreClm/CoreClm (model mp_d500k1e005g01a002i10f1E). Check the claim that word length and number of meanings cancel out of the copy fidelity, the limits in section 6 (including when six letters beat four, against static6_map.json in C:/GitHub/CoreClm/specs/0047/.artifacts), and whether the new model really reduces to the old one as claimed.` },
  { key: 'literature', prompt: `Lens: literature. Every numbered citation in sections 3, 4, 5, 7 and 10 must support the sentence it is attached to. Start from the checked notes in C:/GitHub/CoreClm/specs/0047/.artifacts/research (dig_*.md; a heading marked corrected means the first claim was too strong), then open the source online for anything doubtful. Look hard for claims stronger than the source, for evidence against the author's ideas that the draft leaves out, and for wrong bibliographic details or wrong abstract/full-text marks.` },
  { key: 'clm-fit', prompt: `Lens: fit with the code. Check section 9 and every statement about the existing code against C:/GitHub/CoreClm/CoreClm/FredholmSolver and C:/GitHub/Softellect/Math (Models.fs, Evolution.fs, Primitives.fs, Tridiagonal.fs, Sparse.fs) and C:/GitHub/Softellect/MathTests. Is it true that the 5D and 6D models need no change in STL? Are unequal and unevenly spaced axes really possible? Can a destination function change information and the code together? What is really tested at which dimension? Is the cost estimate arithmetic and its basis sound (recorded timings are in comments in MathTests/MultidimensionalTests.fs)? Read only; build nothing.` },
  { key: 'reader', prompt: `Lens: the reader. Does the draft answer the task, and does it treat the reader's own ideas fairly, including the later message about the path in word length? Find places where the argument has a gap, where an assumption is presented as a finding, where two sections disagree, where a term is used before it is explained, or where a decision in section 10 cannot be made from what the draft says. Also check the codon-table numbers in sections 3 and 5 by recomputing them from C:/GitHub/CoreClm/specs/0047/.manual/data/DNA_Coding__20221226.csv.` },
]
return await parallel(LENSES.map(l => () => agent(`${COMMON}\n\n${l.prompt}`, { label: `review:${l.key}`, phase: 'Review', schema: SCHEMA }).then(r => ({ lens: l.key, ...r }))))