# Hierarchical Renormalized ε-Machine (`hierarchical-epsilon-machine.scm`)

A self-contained **R7RS Scheme** prototype (with SRFI 1 and SRFI 69) demonstrating **immanent compression** paired with **transcendental meta-search** (alphabet invention) via computational mechanics and Minimum Description Length (MDL) selection.

---

## 1. Theoretical Motivation

In cognitive science and computational mechanics, adaptive intelligence operates across two distinct architectural tiers:

1. **Immanent Inference (Within-Map Traversal):** Given a fixed alphabet of symbols, an **ε-machine** partitions observation histories into equivalence classes called **causal states** ($\mathcal{S}$)—grouping two pasts together if and only if they yield the same conditional probability distribution over future observations. Within a fixed alphabet, this is purely immanent pattern-matching and prediction.
2. **Transcendental Meta-Search (Map Modification):** When long-range dependencies exceed the machine's finite history horizon ($L$), an immanent learner hits a representational ceiling. To escape it, the system must step *outside* its current symbol alphabet, inspect its own state-transition structure for recurrent **cycles** ($S_{\text{anchor}} \xrightarrow{w} S_{\text{anchor}}$), mint a new atomic **macro-symbol** ($M_k$) for that cycle, and rewrite the observation stream.

To prevent the machine from hallucinating structure out of pure randomness, a new alphabet is kept only if it passes a **two-part Minimum Description Length (MDL) acceptance gate**: the dictionary, the machine and the rewritten data must together describe the original input in fewer bits.

---

## 2. How the Code Works

All statistics in the program are **conditional count tables**, which map a context to counts of the symbol that followed it. The context is a history for the empirical P(next | past), a causal state for the MDL code, a decaying history for the online machine (§5.1), and an anchor state for cycle words. A causal state is a merge of history entries.

Each renormalization level $k = 0, 1, \dots$ goes through the following steps.

1. **Causal-State Reconstruction (`infer-epsilon-machine`)**, done in two stages as in Shalizi & Crutchfield's CSSR:
   * **Merge.** Next-symbol counts are collected for every history of length `history-len`. Histories are visited most-frequent first. Each one joins the state it matches best, or founds a new state. The match is decided by an **equivalence test**: by default a **G-test** at α = 0.01 (`make-g-test`), which accounts for sample size. A plain number is read as a Total Variation threshold.
   * **Determinize** (`refine-partition`). States are split until each (state, symbol) pair leads to exactly one successor state. The result is **unifilar**, so its states are causal states of a genuine ε-machine. `infer-epsilon-machine/merge` gives the merge stage alone.
2. **Transition Graph (`build-transition-graph`):** Records $(S_i, x) \to S_j$. Every level report prints `Unifilar: yes/NO` as a check.
3. **MDL (`compute-mdl`)**, in bits, with $|A|$ = distinct symbols at this level (minimum 2), $|S|$ states, $|E|$ edges, $D$ dictionary entries:

   $$L_{\text{total}} = \underbrace{L_{\text{dict}} + L_{\text{topology}}}_{\text{Model}} + \underbrace{\log_2|S| + L_{\text{preq}}}_{\text{Data}}$$

   * $L_{\text{dict}} = \sum_m (1 + |w_m|)\log_2(|A| + D)$ stores the macro definitions.
   * $L_{\text{topology}} = |S|\log_2(|S|+1) + |E|\,(\log_2|A| + \log_2(|S|+1))$ stores the machine.
   * The data term codes the start state, then $L_{\text{preq}}$. That is a **prequential** code: each symbol is coded from its causal state with a Krichevsky–Trofimov estimator that uses only *earlier* counts. The first $L$ symbols have no state yet and share one order-0 KT code, so a longer history buys no discount on them. Because the machine is unifilar, a decoder holding the topology can track the state from the symbols it has already decoded. So this is an actual decodable description, and it includes the cost of learning the transition probabilities.
   * $C_\mu$ (entropy of the state-visit distribution) and $h_\mu$ (plug-in entropy rate) are printed for interpretation. They are not terms of $L_{\text{total}}$.
4. **Cycle Extraction (`find-cycle-candidates`):** For every position in state $S$, it finds the first return to $S$ and records the word $w$ ($2 \le |w| \le 6$) as a cycle $S \xrightarrow{w} S$. Candidates are ranked by count.
5. **Alphabet Invention (`rewrite-anchored`):** A macro $M := w$ replaces $w$ **only where it starts in its anchor state $S$**. Because the machine is unifilar, reading $w$ from $S$ always ends in $S$ again, so every replaced span is a closed state-to-state path. Macros may contain earlier macros. `expand-stream` inverts the rewrite, and every run ends with a lossless check.
6. **Search and MDL Gate (`renormalize-hierarchy/beam`):** Each search node is one level. Its children each mint one macro from the node's top-k cycles, anchored on that node's own machine. The gate works in one of two modes:
   * **Strict** (`renormalize-hierarchy`, greedy: top-k = beam width = 1). Every step must lower total MDL, or renormalization halts.
   * **Lookahead** (beam: top-k 6, width 4). Steps may raise MDL temporarily, and the result is the lowest-MDL node found. A new hierarchy is accepted only if it ends below the starting MDL. This finds structure that pays off only after two or more inventions (Test 4).
7. **Self-Tuned Inference (`settings-grid`, `make-node`):** `history-len` and the test may each be given as a list (`g-test-grid` builds a list of G-tests). Every node then infers one machine per (L, test) setting and keeps the cheapest by the same total MDL, paying $\log_2(\text{number of settings})$ model bits to record the choice. Ties go to the earlier setting. The choice is made afresh at every level, so more memory (an immanent fix) and a new alphabet (a transcendental fix) compete on equal terms (Test 5).
8. **Divergence Diagnosis (`diagnose-divergence`) and the `divergence` gate:** $S(L)$, the number of causal states at history length $L$, is measured for $L = 1, 2, \dots$ while the data support it: on average each distinct history must be seen at least 10 times, and $L \le 12$. A level has **converged** at $L^*$ if $S(L)$ stays constant from $L^*$ to the largest supported $L$, and that range at least doubles $L^*$. It is **diverging** otherwise, as long as at least 4 lengths were measured; with fewer there is too little data to tell. Under the `divergence` gate (lookahead otherwise), only diverging levels may mint macros (Test 6). The gate argument is one of `'strict`, `'lookahead` or `'divergence`.
9. **Model-Class Innovation (`tracked-machine`, `make-tracked-node`):** Under the `divergence` gate, a diverging level may also switch to a richer class of machine instead of minting a macro. An order-$L$ machine reads its state off the last $L$ symbols. A **tracked** finite-state machine follows its own transitions from the start of the stream, so it can remember things no finite window sees, such as the parity of an arbitrarily long run. It is built from the order-$L$ machine for every data-supported $L$:
   * States the test cannot tell apart by prediction are grouped, undoing splits made only for unifilarity.
   * Each (group, symbol) goes to the successor group seen most often on the order-$L$ trajectory, so rare windows that cannot see far enough back do not break the cycle.
   * Groups the tracked machine never visits are dropped.

   Its MDL is the usual model cost plus the class code (step 13). The data cost codes the start state, every symbol from its tracked state, and, whenever the tracked state has no edge for the symbol just read, the next state explicitly. The best $L$ wins. The tracked node has no causal states to rewrite, so no macro is minted on it, but the symbols it reads may be searched further (step 12).
10. **Register Machines (`register-machine`, `make-counter-node`, `make-stack-node`):** The next rungs add one register to a finite control (the order-$L$ machine, including $L = 0$). Each edge carries an operation on the register: push, pop or none. Each symbol is predicted from (state, what the register shows). Two registers share this code (`register-bits`):
   * **Counter.** Push adds a unit, and the control sees only whether the counter is zero. This is enough to match unbounded counts ($a^n b^n$), which no finite-state machine can do.
   * **Stack.** Push stores the symbol just read, and the control sees the top symbol. This is enough for nested, typed structure, such as which kind of bracket closes next, which a counter cannot know.

   Controls with at most 12 edges are tried (`max-register-edges`). Up to 6 edges, every assignment of operations is tried, and coding stops early once it exceeds the best so far. Beyond that, $3^E$ codings are too many, so `register-search` runs a local search instead. It starts from all no-ops and repeatedly takes the best strict improvement among all changes to one edge's operation or to two edges' at once, until none improves. Pairs matter, because a push pays only together with its pop. That is about $4.5E^2$ codings per round, and it can miss the best assignment (Test 6f). An exact branch-and-bound was tried first. It shared coding prefixes and branched only when an edge was first reached, and it found the same winners, but it was no faster than the exhaustive search at 6 or 8 edges (18 s for the whole run at 8), so it was dropped. The model cost is the control topology plus $\log_2 3$ bits per edge for its operation. Data are coded as for the tracked machine: a missing edge, or a pop from an empty register, sends the next state explicitly and empties the register. The report prints the operations and the **peak depth**, which separates genuine counting or nesting from a register used as a small store of finite state.
11. **Nested Machines (`substitution-candidates`, `substitution-fit`, `make-nested-node`):** The last rung is for processes whose causal states never stop multiplying, but whose *renormalization* is finite. At the onset of chaos in the logistic map, chunking gives back the same stream, relabelled, at every level (Crutchfield and Young, 1989). The finite object is then the step from one level to the next: a **substitution** $\sigma$ that maps each symbol to a word, whose fixed point $F = \sigma(F)$ contains the stream. One rule stands for every level, however deep the data go, so the hierarchy closes on itself.

   A measured stream does not start at $F$'s first symbol, an orbit may approach its attractor through a transient, and any symbol may be misread. So the stream is coded as the window of $F$ at an offset $k$, plus a list of exceptions.
   * **Readings.** The stream may also be a *relabelling* of a fixed point, $x = \tau(F)$, with $F$ over hidden letters that $\tau$ merges: a **morphic sequence**, such as Rudin–Shapiro's (four hidden letters, two visible). No substitution on $x$'s own letters has it as a fixed point. But if $\sigma$ is $K$-uniform and $\tau\sigma$ tells the hidden letters apart, then $x$ cut into aligned blocks of $K$ symbols is a fixed point, over the blocks: a macro level, aligned, below the nested machine. So the stream is read as itself and as its blocks of $K = 2, 3, 4$ symbols at every phase, and the readings compete by MDL. Blocks seen only once are not letters but exceptions, spelled out.
   * **Candidate rules.** They are read off the stream's second half, past any transient. Each symbol seen there gets an image among the words seen there at least twice, of 1 to 4 symbols; a symbol not seen there is unused. On a block reading, only uniform rules are searched (every image of 2, 3 or 4 blocks), the case the lift is for. Images are assigned symbol by symbol, and a partial rule is pruned on **closure**: if `x y` occurs, so does $\sigma(x)\sigma(y)$, since $F = \sigma(F)$, so each of its words of up to 5 symbols must occur too. A misread symbol makes pairs $F$ lacks, so closure may fail on up to 5% of the pair occurrences. A rule needs a seed, a symbol whose image starts with itself and is longer than 1. The search makes at most 20000 closure tests per reading, and readings with more than 8 letters are not tried.
   * **Fit.** For each seed, a rule is rejected if the letter frequencies of its fixed point (computed from counts alone) differ from the second half's by more than 0.1. The 256 rules with the closest frequencies are fitted. $F$ is grown to $4n$ symbols, and the stream's second half is cut into words of 16 symbols. Knuth–Morris–Pratt matching finds where each word occurs in $F$, and each place votes for an offset: a word with a misread symbol votes for nothing, or for the wrong place, and the clean ones agree. The 32 offsets with the most votes are scored with their exceptions. A seed is rejected early if none of the last four words occurs in $F$.
   * **Code.** With $|A|$ symbols and $n$ in the stream: $\log_2 4 = 2$ bits to name the block length (1 for the stream itself), $\log_2|A|$ for the seed, $|A|\log_2 5$ for the image lengths (0 for unused symbols), and $\log_2|A|$ per image symbol. Then $\log_2(3n + 1)$ for the offset, uniform over $F$'s start positions, since no offset is more natural than another. The exceptions take an Elias gamma code for their number $e$, then $\log_2\binom{n}{e}$ for where they are and $\log_2(|A| - 1)$ each for what they are instead. Since $\log_2\binom{n}{e} \approx n H(e/n)$, this is a binary channel whose error rate is learned: a transient costs a few exceptions, and noise at rate $p$ throughout costs about $H(p)$ bits a symbol. A block reading also pays $\log_2 K$ for the phase, an Elias gamma code for the number of blocks and $K \log_2|A|$ to spell each, the symbols before the first block and after the last, and, per exception, 1 bit for whether any are rare blocks (then $\log_2$ of the number of blocks, plus the spelling of a rare one). Last, 1 bit says there are no slips (below). Nothing else: given its length, the stream follows. The lossless check rebuilds the stream from the reading, the rule, the offset and the exceptions, as a decoder would.
   * **Slips.** An inserted or dropped symbol shifts everything after it against $F$, so one offset would leave every later symbol an exception. A slip is a place where the offset changes. Stream symbol $i$ is $F[k(i) + i]$, with $k(i)$ constant between slips. The offsets a stream may slip to are those within 8 of the fit's own offset, and those its probe words vote for over the whole stream. A Viterbi pass over positions and offsets finds where to switch. The result is then costed exactly: an Elias gamma code for the number of slips, $\log_2\binom{n-1}{s}$ for where they are, and, per slip, gamma of the size of the shift and 1 bit for its sign. This replaces the 1 bit that a fit with no slips pays to say so. Only the 4 cheapest fits of a node, and the cheapest of each reading, are refined this way: a rule that only fits with slips may rank far down before it is refined, but it is usually its reading's best. The decoder and the lossless check follow the slips (Test 6k).
   * **Report.** There are no causal states to print, and $C_\mu$ is reported as unbounded. The note gives the reading, the rule, the offset, the exceptions and how many levels the rule stands for.

   Every periodic stream is also a fixed point (`(a a a b)` repeated is the fixed point of `a -> a a a b; b -> a a a b`), but such streams converge, so the gate never offers them a class.
12. **Context Streams (`context-split`, `run-reading`): a level above a class machine.** A tracked, counter or stack machine codes each symbol in a *context* (its state and what the register shows) with a Krichevsky–Trofimov estimator, as if the symbols read in one context were independent. They need not be: the counts a counter matches can follow a pattern of their own. So the symbols read in each context, in order, form a stream of their own. Each is read as **runs** of its most frequent symbol, each closed by another symbol, one token per run: `a a a b a b` reads as `a^3.b a^1.b`. A counter's choice between going on and stopping is such a stream, and its tokens are the counts it matched, so the register's values become the alphabet of the level above. This is Crutchfield's renormalization step, applied to a class machine: the new machine's resources become the next level's symbols. The tokens get a hierarchy search of their own, with every class open to it, so the level above a class machine may chunk, or innovate a class again (up to 2 class levels deep, `max-class-depth`).
   * **Code.** The decoder knows each symbol's context before it reads the symbol, so it can draw it from that context's stream, decoded beforehand. 1 bit says whether any context stream is searched. If so, each context pays 1 bit to say how it is coded: by KT, as before, or by its tokens. Tokens cost their search's MDL, an Elias gamma code for their number, the run symbol, and each kind of token spelled: gamma(run + 1), then the closing symbol or the end of the stream. KT needs none of this. Only streams of at least 16 tokens are searched. The per-context KT costs add up exactly to the machine's KT cost, so the flag bit is the only price when nothing is found.
   * **Lossless check.** It reads each searched context stream as runs again and checks that the search's best node expands to those tokens, and that the tokens expand back to the context stream.
   * Searching a context stream symbol by symbol, without the runs reading, never beat the runs reading on the streams here (6j: 126.22 bits against 45.36) and doubled the run time, so it is not tried. Context streams that recur across a search's nodes are interned, so the search cache answers the repeats.
13. **The class code is complete.** Under the `divergence` gate, every node pays $\log_2 5 = 2.32$ bits to name its class (order-$L$, tracked, counter, stack or nested), the default order-$L$ class included, so the Kraft sum is exactly 1. Under `strict` and `lookahead`, only order-$L$ is possible, and naming it costs nothing. Without this, the default class would get its class for free while the others paid, a code no decoder could read.
14. **Persistent Hierarchy (`online-hierarchy`):** The stream is renormalized segment by segment, and the macros learned so far are kept as a **library**. In each segment's search, every library macro whose word starts at least twice at one anchor state is offered as an extra child, next to the new cycles. Once a library exists, each dictionary entry pays 1 bit to say whether it is a library reference. A reference costs a further $\log_2|\text{library}|$ bits; a new entry is spelled out as above. With no library, there is nothing to flag, and the code is unchanged. After each segment:
   * every library macro's value decays by a factor (below);
   * each macro on the best path is credited with its own **marginal saving** (`macro-credits`): the MDL of the best node with that macro alone inlined, in the stream and in the other macros' words, less the best node's MDL, plus the dictionary bits its entry takes. New macros join the library at that credit. The credits are leave-one-out, so they need not add up to the path's saving. Two macros that do one job between them each get credit for all of it, and a macro kept only on the way to a better one gets about none;
   * a macro whose value has fallen below its spelling cost is **retired**, unless a live macro is spelled with it or it joined on this segment.

   New macros never reuse a library name. The hierarchy's depth is chosen afresh on every segment. The decay is not hand-set, and it is not chosen either. One library is kept for each decay value in 0.5, 0.6, …, 0.9, every library sees every segment, and each segment is coded by a **Bayesian mixture** of the five codes. Each code is weighted by $2^{-\text{its code length on the earlier segments}}$, from a uniform prior. A decoder rebuilds all five libraries from what it has decoded, so it can follow along, and no choice is ever named. The total is at most $\log_2 5$ bits worse than the best decay in hindsight, and less when several decays do about equally well (Test 7).
15. **Self-Tuned Search (`levin-search`) and Refactoring (`refactor-node`):**
   * **Compute is counted as work:** the symbols scanned by inference, summed over every machine inferred (stream length × settings tried, per node). Deeper levels have shorter streams, so they cost less. This is a deterministic stand-in for time: R5RS has no clock, and the output must be reproducible.
   * **Refactoring moves.** A search mints macros bottom-up, so the dictionary can carry redundancy. There are three moves:
     * **inline** $m$: replace it by its word everywhere and drop it;
     * **factor** $e$ out of $f$: rewrite $e$'s word inside $f$'s word as $e$;
     * **mint** $m := w$, for a piece $w$ of any length that repeats inside the dictionary's words. This step comes from Re-Pair grammar compression; a piece's count includes its occurrences in the top-level stream, so a piece used once in a word and once at the top counts as repeated. Candidates are ranked by $(\text{count} - 1)(\text{length} - 1)$, and the piece is rewritten everywhere, top-level stream included.

     All three leave the expansion unchanged, so the result stays lossless and acyclic, and no name is ever reused on a branch. `refactor-node` applies them greedily, after a search, keeping each move only if total MDL drops. Class nodes (steps 9–10) are not refactored.
   * **The search is best-first over moves, generated lazily.** Every node has two ranked lists of moves:
     * **new macros:** library macros first, then cycles by count, of any length;
     * **refactorings,** when that option is on.

     The $k$-th move of a list is tried at priority parent MDL + $\log_2 k$, as if naming it cost $\log_2 k$ bits (Levin's weighting of programs by their length). A child, once made, opens its own lists at its own MDL. So there is no top-k, beam width or maximum word length: a long list is simply explored more slowly. Refactoring moves are ordinary children, searched non-greedily and interleaved with new macros. A node whose stream and dictionary were seen before (up to names) is not inferred again.
   * **How hard to search.** The cost of a search is Levin's $Kt$ = total MDL + $\log_2(\text{work})$, so doubling the compute must buy at least 1 bit. The search is deterministic, so a search with budget $2B$ is the search with budget $B$ continued. One search therefore runs, and $Kt$ is checked each time its work doubles, starting from the root's own inference.
     * **No fixed patience.** The search keeps going while the bits lost to waiting ($Kt$ now minus the best $Kt$ so far) are fewer than the largest $Kt$ gain it has seen at a checkpoint (at least 1 bit). A search that has seen a payoff of $G$ bits bets up to $G$ bits of compute on another one. A search that has seen none stops after about one wasted doubling.
     * **A compute cap.** The search also stops when no move is left, or at 256 root inferences. That is a limit on compute, not a model constant.
     * **The winner** is the best node at the checkpoint with the lowest $Kt$.

---

## 3. Core Experiments (Part I of the output)

Tests 1–4 use `history-len = 2` and the G-test at α = 0.01. Test 5 lets every level choose both, and Test 6 also requires a level to diverge before it innovates, and lets it change model class. Test 7 keeps the learned macros across the segments of a changing stream. Test 8 tunes the search itself and refactors its dictionary, during the search or after it.

### Test 1: `structured-stream` (Block Grammar)
* **Input:** 96 symbols alternating between the blocks `(a b c)` and `(a b d)` (period 6).
* **What happens:**
  * **Level 0.** The history `(a b)` predicts `c`/`d` at 50/50: 3 states, $h_\mu = 0.34$, MDL 84.67 bits.
  * **Level 1.** Greedy mints `M0 := (c a b)` (−14.79 bits). The stream becomes 64 symbols with 4 deterministic states ($h_\mu = 0$).
  * **Level 2.** It mints `M1 := (M0 d a b)`, the whole 6-symbol period (−13.09 bits), leaving 19 symbols.
  * **Result.** The total falls from 84.67 to 56.79 bits, and no further cycle passes the gate.
* **Takeaway:** Alphabet invention overcomes a finite memory window without increasing `history-len`, and the invented symbols stack.

### Test 2: `random-coin-stream` (Hand-Typed "Coin")
* **Input:** 120 symbols over `h`/`t`, typed by hand to look random. They are **not** a fair coin: after `hh` comes `t` 90% of the time, and after `tt` comes `h` 83% of the time.
* **What happens:** The machine keeps that real structure (4 unifilar states, $h_\mu = 0.84$), but no cycle compresses it. The gate rejects, and the alphabet is unchanged at 150.74 bits.
* **Takeaway:** The machine models genuine statistical structure without inventing symbols for it. §5.4 covers true pseudo-random coins.

### Test 3: `regime-shift-stream` (Non-Stationary Switch)
* **Input:** 120 symbols switching at tick 60 from periodic `(x y z)` to periodic `(u v w)`.
* **What happens:**
  * **Level 0.** Batch reconstruction pools both regimes into 6 states. $C_\mu = \log_2 6 = 2.58$ bits, 1 bit more than either regime alone. $h_\mu = 0.05$, because the boundary history `(y z)` is once followed by `u`.
  * **Levels 1–2.** Greedy mints `M0 := (z x y)` (−23.11 bits) and then `M1 := (u v w)` (−42.51 bits).
  * **Result.** The total falls from 132.78 to 67.16 bits.
* **Takeaway:** Global reconstruction absorbs non-stationarity as a mixture of regimes, and the hierarchy still compresses each regime. §5.1 sheds the dead regime instead.

### Test 4: `nested-stream` (Deeply Nested Grammar)
* **Input:** Start from `P = (a b c)`, `Q = (a b d)` and apply the rule `(P, Q) → (P P Q, P Q Q)` twice. That gives blocks of 3, 9 and 27 symbols, and the stream is eight repetitions of the 54-symbol period (432 symbols). Every level hides the choice made at the level above it from a 2-symbol window.
* **4a, greedy:** Minting any single macro first *raises* MDL (by about 15 bits or more), so the strict gate rejects at level 0 (206.42 bits).
* **4b, lookahead beam:** The beam builds **six levels**: `M0 … M5`, 206.42 → 163.6 bits, lossless.
  * Three individual steps raise MDL (+15.18, +22.82, +5.42) before later ones more than repay them.
  * The macros expand to 3, 6, 9, 27, 45 and 54 symbols. This includes the generator's own block sizes (3, 9, 27), and `M5` is exactly one full period (rotated by two symbols, from where the anchors fall).
* **Takeaway:** This is the self-improving loop working over many levels. Each new alphabet makes the next level's structure visible to the same fixed-memory machine, and MDL decides when to stop.

### Test 5: Self-Tuned Inference
Every level chooses its own history length $L \in \{0, \dots, 4\}$ and G-test α ∈ {0.01, 0.001, 0.05} by total MDL. Recording the choice costs $\log_2 15 = 3.91$ bits per level.
* **5a, `period-4-stream`** (`(a a a b)` × 30). At $L = 2$ the history `(a a)` is ambiguous. Fixed $L = 2$ fixes that with a macro (90.81 → 35.79 bits). The tuned machine fixes it with memory first: it picks $L = 3$ (4 deterministic states, 43.23 bits), then still mints `M0 := (a a a b)`, ending at 29.35 bits.
* **5b**: fixed $L = 2$ against the tuned machine, with the same lookahead beam on both:

  | Stream | Fixed MDL (macros) | Tuned MDL (macros) | $L$ by level | What MDL chose |
  |---|---|---|---|---|
  | block grammar (Test 1) | 56.79 (2) | 53.67 (2) | 1 1 4 | $L = 1$ with macros `(b c a)`, `(a M0 b d)` |
  | hand-typed coin (Test 2) | 150.74 (0) | 132.63 (0) | 1 | 1 state, α = 0.001: Test 2's 4-state structure does not pay for itself on 120 symbols |
  | regime shift (Test 3) | 67.16 (2) | 71.07 (2) | 1 2 2 | the same final model as fixed; tuning costs its 3.91 bits |
  | nested grammar (Test 4) | 163.6 (6) | 161.3 (4) | 1 1 2 1 2 | 4 macros instead of 6, switching $L$ between levels |
  | period-4 (5a) | 35.79 (1) | 29.35 (1) | 3 4 | memory, then a macro |
  | golden mean (no `b b`) | 216.69 (0) | 213.17 (1) | 1 1 | $L = 1$, then `M0 := (b a)` (after `b` always comes `a`) |
  | even process (even runs of `b`) | 266.99 (0) | 270.9 (0) | 2 | the same model as fixed |
  | $a^n b^n$ (Test 6) | 275.25 (1) | 266.8 (0) | 4 | no macro |
  | own syntax tree (Test 6) | 1592.31 (0) | 1531.55 (0) | 2 | no macro; searched 2 levels deep |
  | onset of chaos (Test 6g) | 176.72 (5) | 200.27 (4) | 3 3 3 2 1 | a macro at every level, and still no end (6g) |
  | quasicrystal (Test 6) | 141.48 (1) | 117.43 (4) | 4 2 2 4 4 | the same |

* **Takeaway:** How the machine models is now part of what improves. It usually chooses less memory than the hand-set $L = 2$, and it trades memory against new symbols level by level. α almost never matters: it ties on every stream except the coin and one level of the nested grammar. The cost of tuning shows where $L = 2$ was already right (regime shift, even process). The even process has infinite Markov order, so no finite $L$ captures it exactly. That is the divergence signal of step 2 in §6, which tuning alone cannot detect.
* **Quirk:** A short top-level stream may choose a long history (e.g. $L = 4$ at 5a's level 1). Its few irregular leading symbols then fall into the order-0 code, leaving a single deterministic state.

### Test 6: Divergence-Triggered Innovation
The same self-tuned search, but a level may innovate only if its finite-state description diverges (§2, step 8). It may then mint a macro or switch model class: a tracked finite-state machine (step 9), a counter or stack machine (step 10), or a nested machine (step 11), and the level above a class machine searches the symbols it reads (step 12). Innovation now has to be *necessary*, not merely compressive, and the diagnosis says why each stream did or did not innovate. New streams:
* **`anbn-stream`** has 50 blocks $a^n b^n$ with geometric $n$ (mean 2.5). Matching the counts needs a counter.
* **`ast-stream`** is the program's own syntax tree. It is read from `hierarchical-epsilon-machine.scm` with R7RS `read` and turned into a bracket stream: each list becomes an open token, its contents, and a close token. There are two kinds of token: special forms (`define`, `let`, `lambda`, `if`, …) and everything else. Atoms are dropped, and the first 1000 tokens are used. Which kind closes next depends on what is open, which needs a stack.
* **`onset-stream`** is the logistic map $x \mapsto r x (1 - x)$ at the onset of chaos, $r = 3.5699456718709449$ (the accumulation point of period doubling). It follows the orbit of $x_0 = 0.3$ for 512 steps and reads `b` if $x > 1/2$, `a` otherwise.
* **`quasicrystal-stream`** is a rotation of the circle by $w = 1/\varphi^2$ from phase 0.3, read as `a` on $[0, 1 - w)$ and `b` otherwise: a one-dimensional quasicrystal, 512 symbols.
* **`noisy-onset-stream`** is `onset-stream` with each symbol misread (`a` for `b` or back) with probability 0.02; 20 of the 512 are.
* **`slipped-onset-stream`** is `onset-stream` with a random symbol inserted before position 20, and the symbols at 145, 197 and 206 dropped (510 symbols).
* **`rudin-shapiro`** is the Rudin–Shapiro sequence from $i = 777$, 512 symbols, from its definition: symbol $i$ is `a` if the binary digits of $i$ contain an even number of adjacent `1 1` pairs, `b` if odd.
* **`switching-counts`** has 40 blocks $a^n b^n$ whose counts follow a pattern of their own: $n$ is 3 or 9, and switches from one block to the next with probability 0.9 (480 symbols).

  Both are computed in floating point, not from a rule, and both start from a generic point, as a measurement would. From the critical value $r/4$, the map's orbit matches the period-doubling fixed point exactly for at least 16384 symbols. From $x_0 = 0.3$, it starts with a transient and then follows the fixed point from further in.

The tests:
* **6a, `nested-stream`.** $S(L)$ climbs in steps (3 3 6 6 6 12 12 12 9 9 9 9): every block level hides another one further back. Level 0 diverges, and the cheapest innovation is a nested machine, 210.08 → **85.59 bits**. It reads the stream as aligned blocks of 3 and finds `[a b c] -> [a b c] [a b c] [a b d]; [a b d] -> [a b c] [a b d] [a b d]`, from offset 63 with 6 exceptions: **the generator itself**, $P \to P P Q$, $Q \to P Q Q$ with $P_0 = (a\,b\,c)$ and $Q_0 = (a\,b\,d)$ (Test 8d).
  * The stream is 8 periods of the generator's depth-2 word, not its infinite fixed point, and the 6 exceptions are where the repeats depart from the fixed point.
  * Without block readings, the best rule was a symbol-level approximation, `a -> a b d a; b -> b c a b` with `c` and `d` fixed (105.35 bits, 6 exceptions every 27 symbols). Before nested machines, the best path minted `M0 := (a b d)` and used a counter on the $L = 1$ control (172.83 bits), with the counter never above 2: a small register for a few extra finite states, not counting.
* **6b, `even-process-stream`.** Level 0 diverges ($S(L)$ = 2 3 4 5 10), and no macro helps. The tracked machine, built from the $L = 3$ machine, is exactly the even process: `S0` emits `a`/`b` about 50/50 (`a` stays, `b` goes to `S1`), and `S1` must emit `b` and return. That is 2 states and 3 edges, with $C_\mu = 0.93$ and $h_\mu = 0.65$ (true values 0.92 and 0.67), and 273.22 → 224.92 bits.
* **6c, `anbn-stream`.** Level 0 diverges ($S(L)$ = 2 3 6 5 10). No macro and no tracked machine helps, but a counter machine on the $L = 1$ control (states "reading `a`s" and "reading `b`s") does: 269.12 → 168.08 bits.
  * Every `a` after the first in a block adds 1. Every `b` after the first subtracts 1.
  * In the `b` state, a zero counter predicts `a` (the block is matched) and a non-zero counter predicts `b`, both with certainty.
  * The only remaining uncertainty is when a block of `a`s stops, close to the generator's 0.6/0.4.
  * The counter reaches 10, for the longest block ($n = 11$): this is genuine counting.
* **6d, `ast-stream`.** Level 0 diverges ($S(L)$ = 4 4 24 50 under the chosen $\alpha = 0.001$; 4 7 25 54 under 0.01, in 6e). The stack machine on a 1-state control finds the parser's own rule unaided: push on every open, pop on every close, with a peak depth of 12. It takes the stream from 1533.87 to 1252.96 bits.
  * With an empty stack, the next token is a special form 92% of the time: every top-level form is a `define`, except the `cond-expand` and the `import` at the top.
  * Inside a special form, a call opens next about half the time. Inside a call, the next token usually closes it.
  * For comparison: the tracked machine gains nothing (1534.87, level 0 plus its 1-bit context flag). The best counter (1457.48) mostly counts open calls, which roughly says whether the current position is inside a call. MDL-only macro search finds no macro (1531.55).
* **6e**: the divergence gate against Test 5b's MDL-only search, both self-tuned:

  | Stream | $S(L)$, $L = 1, 2, \dots$ | Level 0 | Divergence gate: MDL (macros) | MDL-only: MDL (macros) | Reading |
  |---|---|---|---|---|---|
  | block grammar | 3 3 6 6 6 6 6 6 6 6 6 6 | converged, $L^* = 3$ | 88.38 (0) | 53.67 (2) | memory suffices; macros would only compress |
  | hand-typed coin | 2 4 6 | too few lengths | 134.95 (0) | 132.63 (0) | too little data to tell |
  | regime shift | 6 6 6 6 6 6 | converged, $L^* = 1$ | 136.19 (0) | 71.07 (2) | memory suffices; macros would only compress |
  | nested grammar | 3 3 6 6 6 12 12 12 9 9 9 9 | diverging | 85.59 (0) | 161.3 (4) | new model class: nested machine, `[a b c] -> [a b c] [a b c] [a b d]; [a b d] -> [a b c] [a b d] [a b d]` |
  | period-4 | 2 3 4 4 4 4 4 4 4 4 4 4 | converged, $L^* = 3$ | 45.55 (0) | 29.35 (1) | memory suffices; macros would only compress |
  | golden mean | 2 2 2 2 2 2 | converged, $L^* = 1$ | 221.84 (0) | 213.17 (1) | memory suffices; macros would only compress |
  | even process | 2 3 4 5 10 | diverging | 224.92 (0) | 270.9 (0) | **new model class: tracked finite-state machine, 2 states** |
  | $a^n b^n$ | 2 3 6 5 10 | diverging | 168.08 (0) | 266.8 (0) | **new model class: counter machine, depth 10** |
  | own syntax tree | 4 7 25 54 | diverging | 1252.96 (0) | 1531.55 (0) | **new model class: stack machine, depth 12** |
  | onset of chaos | 2 2 4 5 4 11 10 11 10 15 14 19 | diverging | 58.87 (0) | 200.27 (4) | **new model class: nested machine, `a -> b b; b -> b a`** |
  | quasicrystal | 2 3 3 5 5 5 8 8 8 8 8 13 | diverging | 29.46 (0) | 117.43 (4) | **new model class: nested machine, `a -> a b; b -> a`** |

  Under the divergence gate, every node pays 2.32 bits for the class code (§2, step 13). This is why converged streams cost 2.32 bits more than in Test 5b. Tracked, counter and stack machines pay 1 bit more, to say whether any of their context streams is searched (§2, step 12); here none is. For the syntax tree, the MDL-only search is limited to 2 levels to keep the run time down. The full 8-level search takes about 11 s and gives the same result, no macro.
* **6f, two kinds of matched blocks.** The stream is 30 rounds of $a^n b^n$ then $c^m d^m$ (geometric $n$ and $m$, mean 2.5; 304 symbols). Matching needs a counter, and telling the four phases apart needs the $L = 1$ control with 4 states and **8 edges**, beyond the exhaustive limit. The local search finds a counter machine that takes the stream from 384.01 to **274.37** bits:
  * every `a` after the first of a block pushes, and every `b` after the first pops; every `c` pushes and every `d` pops;
  * the peak depth is 8, so this is genuine counting, over both kinds of block.

  With register controls capped at 6 edges, as before, the best the search finds is a stack machine on a 1-state control, which pushes on `a` and `c` and pops on `b` and `d`: 315.57 bits. With an empty stack it cannot tell which kind of block comes next, so the symbols it reads there alternate, `a c a c …`. Read as runs, that is one token repeated (`a^1.c`), and the level above codes all 30 of them in 12.51 bits (§2, step 12). Without context streams, the same machine costs 350.27 bits (349.27 before the flag bit). On every earlier stream, raising the cap changes nothing: their best controls already had at most 6 edges.
* **6g, `onset-stream`: the onset of chaos.** $S(L)$ = 2 2 4 5 4 11 10 11 10 15 14 19: the states keep multiplying as the history grows, the divergence Crutchfield and Young found at this point. (From the critical value instead of $x_0 = 0.3$ the growth is a clean doubling, 2 2 4 4 4 8 8 8 8 8 8 16; the transient blurs it.) The best order-$L$ machine ($L = 3$, 4 states) costs 241.2 bits. The MDL-only search mints a macro at every level and reaches 200.27, but the levels never end, because each renormalized stream is the one below it, relabelled.
  * The nested machine finds `a -> b b; b -> b a`, from `b`: the period-doubling substitution, with the letters named by the map rather than by convention. The stream is its fixed point read from offset 529, with **3 exceptions**, at positions 4, 10 and 46: the transient, as the orbit settles onto the attractor. A brute-force alignment of the stream against the fixed point gives the same offset and the same three positions. The rule stands for 11 levels of the hierarchy at once.
  * The stream costs **58.87 bits**, all of them model. That is 2 for the reading, 15.87 for the rule (3.91 for the inference setting and 2.32 for the class, which every node pays, 1 for the seed, $2\log_2 5 = 4.64$ for the image lengths and 4 for the images), 10.59 for the offset, 1 for "no slips" (6k), and 29.41 for the exceptions, most of it $\log_2\binom{512}{3}$ for their positions. From the critical value, with no transient and offset 0, the same rule costs 30.46 bits.
  * The quasicrystal (6e) gives the Fibonacci substitution, `a -> a b; b -> a`, from offset 60 with no exceptions, at 29.46 bits.
  * Neither stream contains its rule: the data come from a map of the interval and a rotation of the circle. Neither rule was given to the program either, and nothing about the class is specific to them: it tries every substitution with images of up to 4 symbols.
* **6h, `noisy-onset-stream`: the onset of chaos, misread.** With 2% of the symbols flipped, $S(L)$ = 2 3 6 14 21 31, and the best order-$L$ machine costs 392.01 bits. The nested machine finds the same rule, `a -> b b; b -> b a`, at the same offset, 529, with **23 exceptions**: exactly the 20 flipped symbols and the transient's 3, at 4, 10 and 46. It costs **170.28 bits**, most of them the exceptions' positions, about $512\,H(23/512) = 135$ bits. The noise is paid for once, at its own rate, instead of corrupting every level of a hierarchy.
* **6i, `rudin-shapiro`: a morphic sequence.** To an order-$L$ machine the Rudin–Shapiro sequence looks like a fair coin: one state, $h_\mu = 1.0$, 527.26 bits. No substitution on `a` and `b` has it as a fixed point. Read as aligned blocks of 2 from phase 1, it is the fixed point of `[a a] -> [a a] [a b]; [a b] -> [a a] [b a]; [b a] -> [b b] [a b]; [b b] -> [b b] [b a]`, from offset 389 with no exceptions: **64.1 bits**. This is the textbook rule (`a -> a b`, `b -> a c`, `c -> d b`, `d -> d c`, relabelled two to one), with each hidden letter named by the pair of symbols its image produces. The offset is the stream's start, 777, in blocks: the second block starts at symbol 778 = 2 × 389.
  * The block level is an aligned macro level, as in chunking. What is new is that the level below the nested machine is chosen *for* the rule: the blocks are the letters on which the renormalization closes.
  * With 2% of symbols misread, the same rule is found with 11 exceptions (149.9 bits); the paperfolding sequence, another morphic sequence, gives a 2-block rule at 62.1 bits (147.97 with 2% misread). These runs are not part of the program's output.
* **6j, `switching-counts`: a level above the counter.** Level 0 diverges ($S(L)$ = 2 4 6 8 10 12 20 22 24 24 24 24) and costs 337.29 bits. The counter machine of 6c is found again, on the same $L = 1$ control. On its own it costs 189.23 bits, because its one uncertain context, "reading `a`s, counter above 0", codes the choice to stop as a coin with $p pprox 0.2$, block after block.
  * That context's 200 symbols, read as runs, are 40 tokens of two kinds, `a^7.b` and `a^1.b`: the counts 9 and 3, less the two `a`s read before the counter is above 0.
  * The search over the tokens finds an order-1 machine with 2 states: a long block is followed by a short one, and a short by a long, 9 times in 10. The tokens cost 45.36 bits, and the stream **118.05 bits** in all, 71 bits less than the counter alone.
  * The counter is the level that matches; the level above it sees the pattern in what was matched. Searched symbol by symbol instead, the context stream `a a a a a a a b a b …` costs 126.22 bits, against 148.54 under KT, and that search innovates a counter again, to count the runs. Read as runs, the counts are symbols, and an order-1 machine is enough.
* **6k, `slipped-onset-stream`: the onset of chaos, with slips.** One inserted symbol and three dropped ones shift the rest of the stream against the fixed point. A single offset then leaves most later symbols as exceptions, and the best order-$L$ machine costs 284.31 bits. With slips (§2, step 11), the nested machine finds `a -> b b; b -> b a` from offset 529, as in 6g, slipping at 18 (−1), 146 (+1), 197 (+1) and 205 (+1), with the transient's 3 exceptions: **102.21 bits**.
  * The insertion went in before position 20 and is placed at 18. The fixed point reads the same either way there, so the code cannot tell, and the slip costs the same. The three drops are placed at 146, 197 and 205, against 145, 197 and 206 by the generator's count. The last two differ by the earlier slips' shifts.
  * The slips cost about 43 bits: where they are, $\log_2\binom{509}{4}$, plus a sign and a size each. Coded as misreads instead, everything after the first slip would be an exception.
  * Not part of the output: with 8 slips the rule is found with 7 exceptions (167.55 bits, against 313.33). The quasicrystal with 4 slips is found exactly, every slip with no exception (72.87 bits, against 225.24).
* **Takeaway:** The two criteria answer different questions. Divergence asks whether the current class of model is *failing*; MDL asks whether an innovation *pays*. Every periodic stream here is finite-state in principle, so the divergence gate innovates only where the order-$L$ machine cannot settle within the data, and it leaves the compression MDL finds elsewhere on the table. Where it does innovate, it climbs the ladder only as far as the data require:
  * a tracked finite-state machine for the even process (finite state, infinite Markov order);
  * a counter for $a^n b^n$ (unbounded counts), with a level above it when the counts follow a pattern (6j);
  * a stack for its own syntax tree (unbounded, typed nesting);
  * a nested machine for the onset of chaos and the quasicrystal (unboundedly many states, but a finite rule for the renormalization itself), with misread symbols as exceptions and, for a relabelled rule, a level of aligned blocks below it.

  The richer classes are offered only under the divergence gate: divergence is what calls for a new class.
* **Limits of the signal.** The plateaus are noisy: the nested grammar's count *falls* from 12 to 9, and level 1's count jumps at the data limit. With 432 symbols, the data never support the $L \approx 27$ at which the 54-symbol period would finally converge. The syntax tree needs 1000 tokens before 4 history lengths are supported. The thresholds (10 per history, doubling, 4 lengths) are hand-set: they are step 5's to tune.
* **Limits of the classes.**
  * A register starts empty, so a stream that starts mid-block or mid-nesting pays for a resync.
  * Register operations are searched exactly up to 6 edges and locally up to 12 (6f); larger controls are not tried.
  * A stack pushes only the symbol just read.
  * A nested machine tolerates a transient, any starting point, misread symbols throughout (6h), a relabelling whose rule is uniform (6i), and a few inserted or dropped symbols (6k). It does not find relabelled rules that are not uniform, or images longer than 4 symbols. Slips are found only on the stream's own reading. On a block reading, an inserted or dropped symbol moves every later block boundary, so Rudin–Shapiro with 3 slips is not found (574.7 bits for the best rule, against 526.23 for an order-$L$ machine; not part of the output). An offset can slip only to within 8 of the first one, or to an offset the probe words vote for. The offset needs some clean 16-symbol words, a share $(1-p)^{16}$ of them: at 10% misread (about 3 of the 16 words clean) both 6g streams still give their rules, and the votes run out somewhere beyond that.
  * A register machine's printed "Causal States" counts its (state, register view) contexts, and its $C_\mu$ and $h_\mu$ are computed over those contexts.

### Test 7: Persistent Hierarchy
One stream in nine 72-symbol segments, drawn from three regimes:
* **block:** Test 1's block grammar, with two levels of structure;
* **cycle:** a period-3 cycle `x y z`, with one level;
* **coin:** a pseudo-random coin, with none.

Each segment is renormalized twice, with the same lookahead search at fixed $L = 2$:
* **fresh:** from scratch;
* **library:** with the macros kept from earlier segments (§2, step 14).

The library decay is not chosen: each segment is coded by a mixture over the five decays (§2, step 14). Bits per segment:

| seg | 0.5 | 0.6 | 0.7 | 0.8 | 0.9 | mixture |
|---|---|---|---|---|---|---|
| 1–4 | 156.54 | 156.54 | 156.54 | 156.54 | 156.54 | 156.54 |
| 5 | 32.2 | 24.49 | 24.49 | 24.49 | 24.49 | 24.81 |
| 6–8 | 181.28 | 181.28 | 181.28 | 181.28 | 181.28 | 181.28 |
| 9 | 55.23 | 57.23 | 57.23 | 35.14 | 35.14 | 36.14 |
| **total** | 425.26 | 419.56 | 419.56 | 397.46 | 397.46 | **398.78** |

* The decays agree until a macro is retired. Segment 5 is the first to tell them apart: 0.5 has forgotten the cycle.
* The mixture pays 0.32 bits there, and 1 bit on segment 9, where only 0.8 and 0.9 still remember the upper block macro, and they hold about half the weight.
* The batch choice, the best decay in hindsight (0.8) plus $\log_2 5 = 2.32$ bits to name it, costs 399.78. The online mixture is 1 bit cheaper and needs no second pass over the stream.

The detailed run is the decay with the most weight at the end, 0.8. Nothing is retired there:

| seg | regime | fresh | library | levels | macros (= re-used, + new) | library after |
|---|---|---|---|---|---|---|
| 1 | block | 55.23 | 55.23 | 2 | +M0 +M1 | M0 M1 |
| 2 | block | 55.23 | 33.97 | 2 | =M0 =M1 | M0 M1 |
| 3 | cycle | 31.2 | 32.2 | 1 | +M2 | M0 M1 M2 |
| 4 | block | 55.23 | 35.14 | 2 | =M0 =M1 | M0 M1 M2 |
| 5 | cycle | 31.2 | 24.49 | 1 | =M2 | M0 M1 M2 |
| 6 | cycle | 31.2 | 24.49 | 1 | =M2 | M0 M1 M2 |
| 7 | coin | 80.36 | 80.36 | 0 | | M0 M1 M2 |
| 8 | coin | 76.43 | 76.43 | 0 | | M0 M1 M2 |
| 9 | block | 55.23 | 35.14 | 2 | =M0 =M1 | M0 M1 M2 |

Over the 9 segments the library saves 72.55 bits: 471.33 bits fresh, against 398.78 with the library and the mixture.
* **The hierarchy grows and sheds levels with the stream.** Its depth is 2 on block segments, 1 on cycles and 0 on the coin.
* **Known structure is cheaper the second time.** Citing `M0 := (c a b)` and `M1 := (M0 d a b)` costs 1 + $\log_2 |\text{library}|$ bits each instead of their spelling. That is the whole 21.26-bit gain on segment 2. Once a library exists, a new macro pays 1 bit more, for the flag that says "new" (segment 3: 32.2 against 31.2).
* **Retirement is available but does not pay here.** At a decay of 0.7, the block macros are retired after the two coin segments, the upper one first. `M1` (14.04-bit spelling) has fallen to 12.4 bits of value. That leaves `M0` (9.29 bits, value 7.32) spelling no live macro, so it goes too. Segment 9 re-learns both (57.23 bits instead of 35.14). The marginal credits explain the order: on segment 1, `M1` is credited with 28.17 bits and `M0` with only 16.64. Without `M0`, `M1`'s word spells `c a b` out and still does most of the work, while without `M1` the upper level is lost. With equal shares, before this change, both were credited alike, `M0` outlived `M1`, and only the upper level was re-learned (47.01 bits). At 0.5 the cycle macro is also retired after one absence and re-learned. On this stream the regimes keep coming back, so the code length prefers a long memory. A stream whose regimes do not return would make retirement pay.
* **Every segment stays lossless.** Each retirement rule uses only quantities a decoder recomputes from earlier segments, so the per-segment code lengths add up to a code for the whole stream.
* **Limits.**
  * Renormalization runs per segment, not tick by tick on the decayed-count machine of §5.1.
  * Only the dictionary persists, not the machines.
  * The segment boundaries are given here; Test 7b asks whether they should be cut at all.
  * A path's saving is shared equally among its macros. This is crude: a macro that only pays together with a later one, as on a lookahead path, gets credit it did not earn alone.
  * The mixture runs one library per decay value, so it costs five times the compute of a single library, and the values come from a fixed grid of five.

### Test 7b: Are the Boundaries Worth Cutting?
Test 7 is handed its segment boundaries, for free. Here the program finds them itself, and then asks whether cutting pays.
* **Finding them (`segment-stream`).** Each candidate segment is coded on its own, by an adaptive Krichevsky–Trofimov code of order $L = 0$, 1 or 2 ($\log_2 3$ bits to say which), with counts starting from zero. Its length takes an Elias gamma code. Dynamic programming finds the cheapest set of cuts exactly, in about 0.1 s for 648 symbols. This code is a cheap stand-in for the hierarchy's: it proposes cuts.
* **Deciding.** The hierarchy disposes. Each stream is coded three ways, every segment paying an Elias gamma code for its length:
  * uncut, by one hierarchy search over the whole stream;
  * cut where the regimes really change;
  * cut where `segment-stream` says.

  Cut streams are coded with the persistent library and the mixture over decays, as in Test 7.

| Stream | Given lengths | Detected lengths | Uncut | Given cuts | Detected cuts |
|---|---|---|---|---|---|
| Test 7 | 72 × 9 | 648 (no cut) | **388.83** | 515.78 | 388.83 |
| shared alphabet | 72 60 48 90 51 72 72 | 74 57 190 72 72 | **368.29** | 412.55 | 388.99 |
| long regimes | 216 180 240 200 | 218 178 241 199 | **514.98** | 557.33 | 532.71 |

* **The shared-alphabet stream** has the three regimes of Test 7 over one alphabet: the block grammar, a coin on `a` and `b`, and the cycle `c b a`, in segments of uneven length. **The long-regimes stream** alternates the block grammar and the coin, three times as long.
* **The boundaries are found.** Where a coin meets the block grammar, the detected cut is within 2 symbols of the true one. The cycle and the block grammar are merged: their order-2 contexts do not overlap, so one code serves both, and no cut is needed between them.
* **Cutting never pays here.** On all three streams the uncut hierarchy is cheapest, even before the cuts are paid for on the long stream (514.98 against 532.71 − 30 for the lengths).
  * On Test 7's stream the regimes use disjoint symbols, so the order-2 code finds no cut. The uncut hierarchy (369.83 bits plus 19 for the length) is cheaper even than Test 7's 398.78, which got its 9 boundaries for nothing.
  * Where the regimes share symbols, the renormalized stream separates them anyway: macros turn the block regions into symbols of their own, and the machine on the top level is a regime switch, learned rather than cut.

  The persistent library earns its keep *across* streams, when each must be coded as it arrives. Within one stream, the hierarchy is already its own segmenter.

### Test 8: Self-Tuned Search and Refactoring
* **8a, greedy refactoring after the search.** Test 4b's lookahead search ends with six macros at 163.6 bits. Eleven greedy moves take the dictionary to four macros and **95.91 bits**, with the lossless check passing:
  * The largest move mints `(d a b)`, a piece repeated in five words, saving 18.16 bits.
  * The top level becomes `(M8 M7 d)` eight times.
  * The dictionary is `M8 := (a b)`, `M1 := (c M8 d M8)`, `M9 := (c M8 M1 M1 d M8)` and `M7 := (c M8 M1 M9 M9 M1)`, in the rotated phase the search chose.
  * For comparison: inlining and factoring alone reach 137.79 bits.
* **8b, refactoring searched as moves.** The Levin search over new macros and refactorings, on the same stream, reaches **76.3 bits**.
  * **The path.** It interleaves 6 new macros with 16 refactorings, and some steps raise MDL on the way: `M3 := (M2 M0 M1 c)` costs +37.77 bits before the refactorings that it enables pay it back.
  * **The final dictionary names the generator's levels, in the generator's own phase:**
    * `M8 := (a b c)` = $P$ and `M0 := (a b d)` = $Q$;
    * `M10 := (M8 M8 M0 M8 M0 M0)` = $PPQ\,PQQ$ = $P_1Q_1$;
    * `M12 := (M8 M8 M0 M10 M10 M8 M0)` = $P_1\,(P_1Q_1)(P_1Q_1)\,PQ$, so `M12 M0` = $P_1P_1Q_1\,P_1Q_1Q_1$ = $P_2Q_2$, one full period.
  * **The top level** is `(M12 M0)` eight times: the 8 periods.
  * **What is missing:** $P_1$ and $Q_1$ apart, and $P_2$ and $Q_2$. Test 8d asks whether naming them would pay.
  * **The choice:** it is made at 13844 work, and the search spends 110602 confirming it, which is the 256-root cap.
  * **What made the difference.** Counting a piece's uses in the top-level stream, not only inside words (§2, step 15). Before that, this search reached 95.7 bits, with $P$ and $Q$ unnamed.
* **8c, every core stream** (fixed $L = 2$). Work is the number of symbols scanned. Macros are counted after the Levin search alone, after refactoring it, and after the search with refactoring moves.

  | Stream | Hand-set beam: MDL | Hand-set beam: work | Levin: MDL | Levin: work at choice | Levin: spent | Refactored after: MDL | With refactoring moves: MDL | With refactoring moves: spent | Macros (Levin / after / with) |
  |---|---|---|---|---|---|---|---|---|---|
  | block grammar | 56.79 | 817 | 56.79 | 198 | 448 | 31.92 | **27.43** | 24594 | 2 / 2 / 1 |
  | hand-typed coin | 150.74 | 6174 | 150.74 | 329 | 1009 | 150.74 | 150.74 | 979 | 0 / 0 / 0 |
  | regime shift | 67.16 | 1144 | 67.16 | 244 | 502 | 67.16 | **63.3** | 3848 | 2 / 2 / 2 |
  | nested grammar | 163.6 | 14676 | 163.6 | 6969 | 110595 | 95.91 | **76.3** | 110602 | 6 / 4 / 4 |
  | period-4 | 35.79 | 318 | 35.79 | 318 | 318 | **25.2** | **25.2** | 3983 | 1 / 1 / 1 |
  | golden mean | 216.69 | 16654 | 216.69 | 740 | 2492 | 216.69 | 216.69 | 2487 | 0 / 0 / 0 |

  * **Searching refactorings as moves combines both optima.** It finds the generator's levels *and* goes deeper than greedy refactoring after the search. On the block grammar it reaches 27.43 bits (against 56.79 and 31.92), on the regime shift 63.3 (where greedy refactoring finds nothing), and on the nested grammar 76.3 (against 163.6 and 95.91).
  * **No hand-set search constants remain.** Top-k, beam width, cycle and piece length, the ladder, the first budget and the patience are all gone. The Levin search matches the hand-tuned beam on every stream, with a cheaper chosen point: 329 against 6174 on the coin, and 740 against 16654 on the golden mean.
  * **The stopping rule adapts to the stream.** Streams with no payoff stop after one wasted doubling (coin: 1009 spent, against 3863 with a fixed patience of 3). Streams with big payoffs keep searching up to the cap.
  * **$Kt$ charges for compute, but here it never has to give up bits for it.** Every row with refactoring moves is at least as good as the row without.
* **8d, the search's grammar against the generator's own.** The nested grammar is generated by $P_0 = (a\,b\,c)$, $Q_0 = (a\,b\,d)$, $P_k = P_{k-1}P_{k-1}Q_{k-1}$ and $Q_k = P_{k-1}Q_{k-1}Q_{k-1}$, with top level $(P_dQ_d)^*$. For depths 2–4, the generator's grammar (every level named) is priced two ways:
  * by the plain dictionary code;
  * by a **template code** (`template-code?`, off elsewhere), which rewards reuse *across* levels. A template is a word with variables, such as $(x\,x\,y)$, and an entry can be coded as an instance of one, by its arguments. So every $P_k$ shares one template and every $Q_k$ another, as in the generator's own rules. Templates are found by anti-unifying entries of equal length and are chosen greedily while they save bits. One extra bit says whether templates are used, so the code stays complete.

  | depth | length | search: MDL | search: macros | generator, plain code | generator, template code | generator: macros |
  |---|---|---|---|---|---|---|
  | 2 | 432 | **76.3** | 4 | 88.85 | 89.85 | 6 |
  | 3 | 648 | **116.14** | 5 | 122.0 | 122.39 | 8 |
  | 4 | 972 | 161.89 | 4 | 154.4 | **148.64** | 10 |

  * **At depths 2 and 3, the search's grammar is cheaper than the generator's.** Naming every level does not pay at these lengths, under either code. The search is right not to name $P_1$, $Q_1$, $P_2$ and $Q_2$ separately.
  * **At depth 4, the generator's grammar wins**, and the template code widens its lead (148.64 against 154.4): with 5 levels, sharing the two rule shapes pays for itself.
  * **The search does not find it.** At depth 4 it stops at 161.89 bits, with or without the template code, and still at 161.89 with a 16-fold larger compute cap. Its grammar is bottom-up pieces (`M3 := (a b)`, …), and reaching the generator's grammar would need a long run of moves that each raise MDL. So the template code is a better *score* for deep self-similar grammars, but not yet something the search can climb. It stays off in the other tests: on depths 2 and 3 it only costs its 1 bit.
* **Cost.** Once the frontier is a heap rather than a re-sorted list and the move lists are built lazily, the whole program runs in about 10 s (§7), 3 s of it Test 8d. Before those fixes, it took 19 minutes.
* **Limits.**
  * The $\log_2 k$ priority is a heuristic for search order, not a cost charged to the code.
  * Work counts inference only, not cycle extraction or refactoring bookkeeping.
  * The 256-root cap binds on the two streams with large payoffs.
  * The divergence thresholds of Test 6 (10 observations per history, the doubling plateau, 4 lengths) are deliberately not tuned by MDL or $Kt$. Doing so would turn the gate back into MDL-only search (Test 6e): their job is to say when the current class is *failing*, which is a different question from whether an innovation *pays*.

---

## 4. Running the Code

```bash
guile hierarchical-epsilon-machine.scm
```

It is an **R7RS-small program**. It imports `(scheme base)`, `(scheme cxr)`, `(scheme inexact)`, `(scheme read)`, `(scheme write)` and `(scheme file)`, plus two SRFIs:
* **SRFI 1** (lists): only the procedures used, such as `fold`, `find`, `every`, `take`, `iota`, `append-map` and `delete-duplicates`;
* **SRFI 69** (hash tables).

One form comes before the imports, a `cond-expand` that only Guile acts on. Guile imports a program into a module that already has its own `map`, `for-each`, `assoc`, `member`, `vector->list`, `expt` and `log`. Without that form, Guile warns at compile time and again at load time that the R7RS versions replace them. The R7RS versions are the ones the program wants: Guile's own `vector->list` takes no start and end, and its `log` takes no base. So on Guile the form turns that warning off before the imports. Other systems take its empty `else` clause. Strictly, an R7RS program begins with its imports, so this one form is an extension.

It has been tested only with **GNU Guile 3.0.12** (with or without `--r7rs`), where the full run takes about 15 seconds, plus a few for the first compilation. Its body has also been compiled inside a `define-library` that sees nothing but those imports, which checks that it uses nothing else. Other R7RS systems that ship SRFI 1 and 69 (Chibi, Gauche, Sagittarius, or Chicken with the `srfi-69` egg) should work but have not been tried.

Run it from its own directory: Test 6 reads the program's own source as data, so editing the first few hundred lines of the program changes that test's numbers slightly. The random streams come from the program's own Park–Miller generator, in exact-integer arithmetic, rather than SRFI 27, whose sequences differ between systems; so the output is the same everywhere.

The output has two parts: **Part I** runs the core experiments above, and **Part II** runs the extensions below.

---

## 5. Extensions (Part II of the output)

### 5.1 Online Sliding-Window Splitting & Merging (`online-epsilon-machine`)
* **Mechanism:** Next-symbol counts decay by 0.95 per tick.
  * **Change-points.** A jump in surprise ($-\log_2 P(x \mid \text{state})$ ≥ 3 bits after a calm period) is logged as a change-point.
  * **Forgetting.** Counts and histories whose mass falls below a floor are forgotten, and states with no histories left die.
  * **Splitting.** A history that no longer agrees with its state is split off.
  * **Merging.** Every 10 ticks, states the test cannot tell apart are merged.
* **Demo 5.1a (Test 3's stream):** A change-point is flagged at t = 60. By t = 119 only the 3-state `(u v w)` machine remains ($h_\mu = 0$).
* **Demo 5.1b/c (reversed cycle `abc…` → `acb…`, same alphabet):** Batch pooling blurs every transition to 50/50 ($h_\mu = 1$ bit). The online machine flags t = 61 and recovers 3 deterministic states. In between, it briefly merges everything into one state while old and new counts are evenly mixed.
* **Open:** adaptive decay; determinization and renormalization on top of the online machine.

### 5.2 Search over Renormalization Paths (`renormalize-hierarchy/beam`)
* **Mechanism:** The lookahead beam described in §2.6. An earlier version searched over *sets* of macros at a single level. It did worse than greedy, because two macros chosen together cannot re-anchor on the machine the first one creates. Searching over consecutive levels gets the same multi-macro results and also reaches deeper structure.
* **Demo:** Test 4. The beam also rejects the pseudo-random coin in 5.4b.
* **Open:** the beam is heuristic (width 4, top-k 6, depth capped by `max-levels`), so it can miss paths. Refactoring earlier macros once later ones subsume them is not done.

### 5.3 Closed-Loop ε-Transducers (`infer-epsilon-transducer`, `discover-option`)
* **Mechanism:** Histories are the last $L$ `(action . observation)` pairs. Histories are merged when every shared action yields equivalent next-observation distributions, and the result is then determinized. Determinization matters here: without it, "next to the goal" and "at the goal" merge, and option search follows the wrong edge. An **option** is the shortest action word whose worst-case probability, over all well-visited states, of ending on a target observation is ≥ 0.95.
* **Demo 5.3 (5-cell corridor):** Only the ends are visible, the policy is random, there are 1500 steps, and $L = 3$. This gives 10 unifilar states. The discovered options are `(R R R R)` → `goal` and `(L L L L)` → `door`, and both succeed from all 5 true cells.
* **Open:** renormalizing interaction logs using options as macro-actions; non-random exploration.

### 5.4 Statistical Hypothesis Testing for State Equivalence (`make-g-test`)
* **Mechanism:** A G-test on the 2×k contingency table of two count vectors. The chi-square quantile is exact for df = 1 and 2, and uses Wilson–Hilferty for df ≥ 3. It is now the core pipeline's default.
* **Demo 5.4a:** On 100 pseudo-random fair-coin streams of 120 flips (true machine: 1 state), a TV threshold of 0.15 over-splits **53/100**. The G-test over-splits **3/100**, both with and without determinization.
* **Open:** CSSR's growth of history length up to $L_{\max}$; correction for multiple comparisons.

### 5.5 Continuous / Vector Quantization Front-End (`vq-select`, `vq-encode`)
* **Mechanism:** Lloyd's k-means on vectors with deterministic farthest-first initialization. $k$ is chosen by BIC (shared spherical Gaussian).
* **Demo 5.5:** Test 1's grammar is embedded at the corners of a unit square with noise of sd 0.15. BIC picks $k = 4$, codes match the hidden symbols 99% of the time, and the quantized stream renormalizes like Test 1 (`M0`, `M1`; 83.08 → 50.31 bits).
* **Open:** codes chosen for predictive value (information bottleneck); joint MDL over quantizer and machine.

---

## 6. Toward the Strong Reading of "Self-Improving"

The program is a hierarchical, self-improving ε-machine in the *chunking* sense. It compresses within an alphabet, invents a new alphabet from its own causal-state structure, and lets MDL decide, over as many levels as the data supports. The strong reading, after Crutchfield's hierarchical ε-machine reconstruction, asks for more. These are the steps, in the order they build on each other:

1. **Self-tuned inference: the machine chooses *how* it models.** History length $L$ and the G-test's α are fixed by hand today. They should be chosen by the same MDL objective, at every level. MDL then weighs *more memory* (a larger $L$, an immanent fix) against *a new alphabet* (a transcendental fix) on equal terms.
2. **Divergence-triggered innovation: the machine notices it is stuck.** Crutchfield triggers innovation when a model class diverges: the number of states (or $C_\mu$) keeps growing as $L$ grows, without converging. That signal should replace "try cycles and see". A level would innovate only when its finite-state description is shown to be failing, and the signal would also say *why*.
3. **Model-class innovation beyond chunking: the machine invents new kinds of machine.** When divergence persists after chunking, the next level should be allowed a richer class, scored by the same MDL. The classes form a ladder. First come finite-state machines tracked from the start, for processes with finite state but infinite Markov order, such as the even process. Then come a counter register for $a^n b^n$-like counting, a stack for nested or context-free structure, and a nested-machine description for self-similar processes. This is the step from "new symbols" to "new computational resources".
4. **Online, persistent hierarchy: the machine keeps what it has learned.** Renormalization should run on the online machine, so the hierarchy grows and sheds levels as the stream changes. The dictionary and machines should be kept across streams as a learned prior, and macros that stop paying their description cost should be retired.
5. **Self-tuned search: the machine improves how it searches.** Beam width, top-k and maximum cycle length should be chosen by MDL gain per unit of compute. Earlier macros should be refactored once later ones subsume them, so the dictionary converges on reusable parts (and, ideally, on the generator's own levels).

Status:
* **Steps 1 and 2 are implemented** (§3, Tests 5 and 6). Step 2 is a diagnostic and an optional gate: it explains *why* a level innovates or not, but it does not replace MDL, because on finite-state streams it gives up compression that MDL finds.
* **Step 3 has four rungs.**
  * Tracked finite-state machines recover the even process (Test 6b).
  * Counter machines recover $a^n b^n$ (Test 6c).
  * Stack machines recover the push/pop structure of the program's own syntax tree (Test 6d).
  * Nested machines recover the period-doubling substitution from the logistic map at the onset of chaos, and the Fibonacci substitution from a quasicrystal, both observed from a generic starting point: the transient becomes a few exceptions, and the start an offset into the fixed point (Test 6g). Misread symbols become exceptions too (6h), inserted and dropped ones become slips of the offset (6k), and a relabelled rule, such as Rudin–Shapiro's, is found below a level of aligned blocks (6i). This closes the ladder described in step 3: one rule stands for the whole infinite hierarchy.
  * A class machine is no longer the top of the search. The symbols it reads in each context are searched again, read as runs, so the counts a counter matches become the next level's alphabet, and their pattern is found there (6j, and 6f with a capped control).

  Open on this step:
  * nested machines for inserted or dropped symbols under a block reading (they are found on the stream's own reading, 6k), for relabelled rules that are not uniform, and for substitutions whose images are themselves random;
  * stacks that push something other than the symbol just read;
  * a second class level that the data choose. The search above a class machine may innovate a class itself, but on the streams here it never needs to. Blocks $(a^3 b^3)^k (a^7 b^7)^k$ would need a counter above a counter, for the $x^k y^k$ of the counts, but those tokens diverge only after about 50 rounds (2620 symbols), and on that stream level 1 chooses a stack machine instead (1498.26 → 432.32 bits). This run is not part of the program's output;
  * an exact register search beyond 6 edges: the local search reaches 12 (Test 6f), but can miss the best assignment.
* **Step 4 is implemented per segment** (§3, Test 7). Macros persist as a library that is cheaper to cite than to spell, and the depth of the hierarchy follows the stream. Macros whose decayed savings fall below their spelling cost are retired, and no decay is chosen: the segments are coded by a mixture over the decays.

  Segment boundaries can be detected (Test 7b): an exact MDL segmentation under a cheap code proposes them, within 2 symbols where a coin meets a grammar, and the hierarchy's own code decides whether to cut. On the streams here it never does: one hierarchy over the whole stream separates the regimes itself, more cheaply than any cut.

  Open on this step:
  * renormalizing tick by tick on the online machine (§5.1);
  * segment proposals from the hierarchy's own code rather than a Krichevsky–Trofimov stand-in;
  * keeping machines, not only the dictionary.

  Each macro is now credited with its own leave-one-out saving instead of an equal share of the path's saving (Test 7). The mixture's total does not change.
* **Step 5 is implemented** (§3, Test 8). The search is best-first over lazily generated moves, both new macros and refactorings (inline, factor, Re-Pair-style mint). The search runs under a work budget that is chosen by Levin's $Kt$ as it doubles, with a stopping rule that bets compute in proportion to the largest payoff seen. No beam width, top-k, word length or patience is set by hand. On the nested grammar it recovers the generator's own levels ($P$, $Q$, $P_1Q_1$ and the period $P_2Q_2$, in the generator's phase), at 76.3 bits against 163.6. Naming the remaining levels does not pay at depths 2 and 3. At depth 4 it would, especially under a template code that rewards reuse of rule shapes across levels, but the search does not reach that grammar (Test 8d).

  Open on this step:
  * moves that reach a deep self-similar grammar, such as one that splits a macro along a template, so the template code becomes something the search can climb;
  * a compute cap set by the user's time, not in root inferences.

---

## 7. Known Limitations

* **The MDL code is close, not exact.** The base alphabet is assumed known. The topology code is a simple enumeration rather than an optimal one. Cycle words are capped at 6 symbols of the current level.
* **Stream ends are handled crudely.** The first `history-len` positions have no state, so a word starting there is never rewritten. A few leftover symbols at the stream ends (and at regime boundaries) are pooled into a well-populated state, because the G-test cannot reject a history seen once. This shows up as a high printed $h_\mu$ on short top-level streams (e.g. 1.36 at Test 4's level 6), and the prequential code charges for those symbols.
* **It is meant for streams of a few thousand symbols**, though inference scales to longer ones. Lookups that grow with the stream are indexed:
  * histories are looked up in **Patricia tries** (path-compressed tries), one symbol at a time, read in place from the stream: history tables, state trajectories and determinization. A node's children are an alist up to 16 of them, and a SRFI 69 hash table beyond that;
  * other count tables get a **SRFI 69 hash index** once they have more than 24 contexts. The search's seen set and the divergence cache are hash tables too;
  * list keys are hashed whole (`deep-hash`). Guile's own equal-hash looks only at the first few elements of a list, so histories that differed further back shared a bucket;
  * the search frontier is a **leftist heap**;
  * register operations are **scored with a lean coder**, and the full count table is built only for the winner.

  Small tables stay lists on purpose. In Guile, a SRFI 69 lookup costs about 0.6 µs, ten times a search of a 5-entry alist, and the prequential coder builds thousands of small tables.

  On a random 4-symbol stream of 8000 symbols with $L = 12$, inference takes 0.09 s, against 0.95 s with the earlier association-list tables. With $L = 6$ the two are about level. Even so, the full run took about as long as the association-list version (9–10 s), for two reasons:
  * Guile's R7RS `map`, `for-each`, `assoc` and `member` are written in Scheme, and they cost about 2 s more than its native ones. The program uses `assv` wherever it agrees with `assoc` (symbol and number keys).
  * Guile's SRFI 1 `filter` is written in C and calls back into Scheme for every element, which makes it 16 times slower on short lists. The program therefore defines its own `filter`, the one SRFI 1 procedure it does not import.
  Searches that the tests ask for twice (a level-by-level report, then a row of Test 6e or Test 8) are cached, keyed on their arguments and the five globals they read, with their work replayed for Test 8's accounting. The cache saves about 1 s, the self-similar streams of Tests 6g–6i and 6k add about 4.5 s, and context streams (§2, step 12), including Test 6j, about 2 s, so the run now takes about 15 s. The nested-machine class itself, at every diverging node, with all ten of its readings, takes about 2 s of that.
* **It is tested only on Guile.**
