/// How many passes a loop makes per entry, at most, and why.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Cap {
    /// It counts to a literal: the passes its code states.
    Counted(u32),
    /// Its end depends on data: the lowering's iteration limit for the stage.
    Limited(u32),
}

impl Cap {
    /// The passes.
    pub fn passes(self) -> u32 {
        match self {
            Cap::Counted(n) | Cap::Limited(n) => n,
        }
    }
}

/// One loop.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Loop {
    /// The header block.
    pub header: usize,
    /// The blocks whose edge to the header is a back edge, in block order.
    pub latches: Vec<usize>,
    pub cap: Cap,
    /// The innermost loop around this one (an index into [`Nest::loops`]).
    pub parent: Option<usize>,
    /// How many loops are around this one (0: outermost).
    pub depth: u32,
    /// Blocks in the loop, the header included.
    pub blocks: usize,
    /// Every loop around this one (indices into [`Nest::loops`]), innermost first.
    pub around: Vec<usize>,
}

/// A program's loops, by their headers' place in reverse postorder.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Nest {
    pub loops: Vec<Loop>,
}

/// The blocks reachable from block 0, in reverse postorder, as larp's
/// `ir::reverse_postorder` orders them (depth first, successors in the order given).
pub fn reverse_postorder(succs: &[Vec<usize>]) -> Vec<usize> {
    if succs.is_empty() {
        return Vec::new();
    }
    let mut seen = vec![false; succs.len()];
    let mut post = Vec::with_capacity(succs.len());
    let mut stack = vec![(0usize, 0usize)];
    seen[0] = true;
    while let Some(top) = stack.last_mut() {
        let (b, i) = *top;
        top.1 += 1;
        match succs[b].get(i) {
            Some(&s) if !seen[s] => {
                seen[s] = true;
                stack.push((s, 0));
            }
            Some(_) => {}
            None => {
                post.push(b);
                stack.pop();
            }
        }
    }
    post.reverse();
    post
}

/// The loops of a program whose block `b` goes on to `succs[b]` (block 0 the entry). `cap`
/// gives a header's cap, with the test the lowering gives `counted.rs` for which of the
/// header's predecessors are back edges.
pub fn find(
    succs: &[Vec<usize>],
    mut cap: impl FnMut(usize, &dyn Fn(usize) -> bool) -> Cap,
) -> Nest {
    let order = reverse_postorder(succs);
    let mut rpo = vec![usize::MAX; succs.len()];
    for (n, &b) in order.iter().enumerate() {
        rpo[b] = n;
    }
    let mut preds = vec![Vec::new(); succs.len()];
    for (b, ss) in succs.iter().enumerate() {
        for &s in ss {
            preds[s].push(b);
        }
    }
    let reached = |q: usize| rpo[q] != usize::MAX;
    let mut found: Vec<(usize, Vec<usize>, Cap, Vec<bool>)> = Vec::new();
    for &h in &order {
        let back = |q: usize| reached(q) && rpo[h] <= rpo[q];
        let mut latches: Vec<usize> = preds[h].iter().copied().filter(|&q| back(q)).collect();
        if latches.is_empty() {
            continue;
        }
        latches.sort_unstable();
        latches.dedup();
        let c = cap(h, &back);
        // the natural loop: what reaches a latch without passing the header
        let mut inside = vec![false; succs.len()];
        inside[h] = true;
        let mut work = Vec::new();
        for &l in &latches {
            if !inside[l] {
                inside[l] = true;
                work.push(l);
            }
        }
        while let Some(n) = work.pop() {
            for &q in &preds[n] {
                if reached(q) && !inside[q] {
                    inside[q] = true;
                    work.push(q);
                }
            }
        }
        found.push((h, latches, c, inside));
    }
    let size = |inside: &[bool]| inside.iter().filter(|&&x| x).count();
    let loops = found
        .iter()
        .map(|(h, latches, c, inside)| {
            let mut around: Vec<usize> = (0..found.len())
                .filter(|&o| found[o].0 != *h && found[o].3[*h])
                .collect();
            // innermost first: the smallest loop around is the nearest
            around.sort_by_key(|&o| (size(&found[o].3), rpo[found[o].0]));
            Loop {
                header: *h,
                latches: latches.clone(),
                cap: *c,
                parent: around.first().copied(),
                depth: around.len() as u32,
                blocks: size(inside),
                around,
            }
        })
        .collect();
    Nest { loops }
}

/// A count that stops at `u64::MAX` and says so.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Default)]
pub struct Count {
    /// Whether the true count is past `u64::MAX` (then `value` is `u64::MAX`).
    pub saturated: bool,
    pub value: u64,
}

impl Count {
    pub const ZERO: Count = Count {
        saturated: false,
        value: 0,
    };

    fn of(v: Option<u64>) -> Count {
        match v {
            Some(value) => Count {
                saturated: false,
                value,
            },
            None => Count {
                saturated: true,
                value: u64::MAX,
            },
        }
    }

    /// `self` times `n`.
    pub fn times(self, n: u32) -> Count {
        if self.saturated {
            return self;
        }
        Count::of(self.value.checked_mul(u64::from(n)))
    }

    /// `self` plus `o`.
    pub fn plus(self, o: Count) -> Count {
        if self.saturated || o.saturated {
            return Count::of(None);
        }
        Count::of(self.value.checked_add(o.value))
    }
}

/// The passes loop `i`'s header takes per run of the program when every loop runs to its
/// cap: its cap times those of the loops around it.
pub fn chain(nest: &Nest, i: usize) -> Count {
    let mut c = Count::of(Some(1));
    let mut at = Some(i);
    while let Some(n) = at {
        let l = &nest.loops[n];
        c = c.times(l.cap.passes());
        at = l.parent;
    }
    c
}

/// The worst case of one lane: the largest product of caps along a chain of nested loops
/// (0 without loops).
pub fn worst_case(nest: &Nest) -> Count {
    (0..nest.loops.len())
        .map(|i| chain(nest, i))
        .max()
        .unwrap_or(Count::ZERO)
}

/// The passes of every loop together, each as [`chain`] counts it: what one lane can take of
/// back edges and exits in all.
pub fn all_loops(nest: &Nest) -> Count {
    (0..nest.loops.len())
        .map(|i| chain(nest, i))
        .fold(Count::ZERO, Count::plus)
}

/// Whether larp's loop budget counts a program's loops as nested (`Lower::nested_limits` on
/// `user01/shader-loop-budget`): a loop cut at the iteration limit whose walk from its back
/// edges reaches another such header. The walk starts at the latches with the header already
/// counted in, then goes on through every predecessor not yet counted; a header that is its
/// own latch (a loop of one block) is walked through too, so it takes in whatever reaches it
/// and any limited loop before it counts as nested in it. Kept as the budget has it, since the
/// question is where the budget applies.
pub fn budget_nesting(succs: &[Vec<usize>], nest: &Nest) -> bool {
    let order = reverse_postorder(succs);
    let mut rpo = vec![usize::MAX; succs.len()];
    for (n, &b) in order.iter().enumerate() {
        rpo[b] = n;
    }
    let mut preds = vec![Vec::new(); succs.len()];
    for (b, ss) in succs.iter().enumerate() {
        for &s in ss {
            preds[s].push(b);
        }
    }
    let reached = |q: usize| rpo[q] != usize::MAX;
    let limited: Vec<usize> = nest
        .loops
        .iter()
        .filter(|l| matches!(l.cap, Cap::Limited(_)))
        .map(|l| l.header)
        .collect();
    limited.iter().any(|&h| {
        let mut inside = vec![false; succs.len()];
        inside[h] = true;
        let mut work: Vec<usize> = preds[h]
            .iter()
            .copied()
            .filter(|&q| reached(q) && rpo[h] <= rpo[q])
            .collect();
        for &q in &work {
            inside[q] = true;
        }
        while let Some(n) = work.pop() {
            for &q in &preds[n] {
                if reached(q) && !inside[q] {
                    inside[q] = true;
                    work.push(q);
                }
            }
        }
        limited.iter().any(|&o| o != h && inside[o])
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn limited(n: u32) -> impl FnMut(usize, &dyn Fn(usize) -> bool) -> Cap {
        move |_, _| Cap::Limited(n)
    }

    /// 0 -> 1 (header) -> 2 -> 1 (back), 2 -> 3 (exit).
    #[test]
    fn one_loop_is_found_with_its_latch() {
        let succs = vec![vec![1], vec![2], vec![1, 3], vec![]];
        let nest = find(&succs, limited(4096));
        assert_eq!(nest.loops.len(), 1);
        let l = &nest.loops[0];
        assert_eq!(
            (l.header, l.latches.clone(), l.depth, l.parent, l.blocks),
            (1, vec![2], 0, None, 2)
        );
        assert_eq!(worst_case(&nest).value, 4096);
        assert!(!budget_nesting(&succs, &nest));
    }

    #[test]
    fn a_block_that_jumps_to_itself_is_a_loop() {
        let succs = vec![vec![1], vec![1, 2], vec![]];
        let nest = find(&succs, limited(8));
        assert_eq!(nest.loops.len(), 1);
        assert_eq!(
            (nest.loops[0].header, nest.loops[0].latches.clone()),
            (1, vec![1])
        );
        assert_eq!(nest.loops[0].blocks, 1);
    }

    /// 0 -> 1 (outer) -> 2 (inner) -> 3 -> 2 | 4; 4 -> 1 | 5.
    #[test]
    fn nesting_follows_the_headers_place() {
        let succs = vec![vec![1], vec![2], vec![3], vec![2, 4], vec![1, 5], vec![]];
        let caps = |h: usize, _: &dyn Fn(usize) -> bool| {
            if h == 1 {
                Cap::Limited(4096)
            } else {
                Cap::Counted(16)
            }
        };
        let nest = find(&succs, caps);
        let by_header = |h: usize| nest.loops.iter().position(|l| l.header == h).unwrap();
        let (outer, inner) = (by_header(1), by_header(2));
        assert_eq!(nest.loops[inner].parent, Some(outer));
        assert_eq!(nest.loops[inner].depth, 1);
        assert_eq!(nest.loops[outer].depth, 0);
        assert_eq!(chain(&nest, inner).value, 4096 * 16);
        assert_eq!(worst_case(&nest).value, 4096 * 16);
        assert_eq!(all_loops(&nest).value, 4096 * 16 + 4096);
        // a counted loop inside a limited one is not where the budget applies
        assert!(!budget_nesting(&succs, &nest));
        let nest = find(&succs, limited(4096));
        assert!(budget_nesting(&succs, &nest));
    }

    /// Two loops one after the other: of two blocks each, they are not nested for the budget;
    /// when the second is one block that jumps to itself, the budget's walk passes through it
    /// to the first, and counts them as nested, though neither lies in the other.
    #[test]
    fn the_budget_counts_a_loop_of_one_block_as_holding_what_reaches_it() {
        // 0 -> 1 -> 2 -> 1 | 3; 3 -> 4 -> 3 | 5
        let apart = vec![vec![1], vec![2], vec![1, 3], vec![4], vec![3, 5], vec![]];
        let nest = find(&apart, limited(4096));
        assert_eq!(
            nest.loops.iter().map(|l| l.depth).collect::<Vec<_>>(),
            [0, 0]
        );
        assert!(!budget_nesting(&apart, &nest));
        // 0 -> 1 -> 2 -> 1 | 3; 3 -> 3 | 4
        let self_loop = vec![vec![1], vec![2], vec![1, 3], vec![3, 4], vec![]];
        let nest = find(&self_loop, limited(4096));
        assert_eq!(
            nest.loops.iter().map(|l| l.depth).collect::<Vec<_>>(),
            [0, 0]
        );
        assert_eq!(worst_case(&nest).value, 4096);
        assert!(budget_nesting(&self_loop, &nest));
        // one self-loop alone has nothing to hold
        let alone = vec![vec![1], vec![1, 2], vec![]];
        assert!(!budget_nesting(&alone, &find(&alone, limited(4096))));
    }

    #[test]
    fn unreachable_blocks_make_no_loop() {
        // 2 <-> 3 never runs
        let succs = vec![vec![1], vec![], vec![3], vec![2]];
        assert!(find(&succs, limited(4)).loops.is_empty());
        assert_eq!(worst_case(&Nest::default()), Count::ZERO);
    }

    #[test]
    fn the_cap_is_asked_with_the_lowerings_back_edge_test() {
        let succs = vec![vec![1], vec![2], vec![1, 3], vec![]];
        let mut asked = Vec::new();
        find(&succs, |h, back| {
            asked.push((h, (0..4).filter(|&q| back(q)).collect::<Vec<_>>()));
            Cap::Counted(3)
        });
        // blocks at or after the header in reverse postorder: the header, its latch, the exit
        assert_eq!(asked, [(1, vec![1, 2, 3])]);
    }

    #[test]
    fn a_product_past_u64_saturates() {
        // five nested loops of 2^20
        let mut succs: Vec<Vec<usize>> = vec![vec![1]];
        for d in 0..5 {
            succs.push(vec![d + 2]);
        }
        // headers 1..=5, then latches 6..=10 back to 5..=1
        succs[5] = vec![6];
        for (k, l) in (6..=10).enumerate() {
            let h = 5 - k;
            succs.push(vec![h, l + 1]);
        }
        succs.push(vec![]);
        let nest = find(&succs, limited(1 << 20));
        assert_eq!(nest.loops.len(), 5);
        assert_eq!(nest.loops.iter().map(|l| l.depth).max(), Some(4));
        let w = worst_case(&nest);
        assert!(w.saturated && w.value == u64::MAX, "{w:?}");
        assert!(all_loops(&nest).saturated);
        // three deep still fits: 2^60
        let three = Count::of(Some(1))
            .times(1 << 20)
            .times(1 << 20)
            .times(1 << 20);
        assert_eq!(
            three,
            Count {
                saturated: false,
                value: 1 << 60
            }
        );
    }

    /// A small random number source (xorshift), so the property needs no crate.
    struct Rng(u64);

    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }

        fn below(&mut self, n: u64) -> u64 {
            self.next() % n
        }
    }

    /// A structured program: a sequence of plain blocks, diamonds and loops.
    enum Part {
        Plain,
        Diamond,
        Loop { passes: u32, body: Vec<Part> },
    }

    fn parts(rng: &mut Rng, depth: u32) -> Vec<Part> {
        (0..1 + rng.below(3))
            .map(|_| match rng.below(if depth < 4 { 4 } else { 2 }) {
                0 => Part::Plain,
                1 => Part::Diamond,
                _ => Part::Loop {
                    passes: 1 + rng.below(4) as u32,
                    body: parts(rng, depth + 1),
                },
            })
            .collect()
    }

    /// The blocks of a program as it is built: each block's successors, and per loop its
    /// header, latch and passes.
    #[derive(Default)]
    struct Built {
        succs: Vec<Vec<usize>>,
        loops: Vec<(usize, usize, u32)>,
    }

    impl Built {
        fn block(&mut self) -> usize {
            self.succs.push(Vec::new());
            self.succs.len() - 1
        }

        /// The parts after block `from`; returns the last block, which falls through.
        fn emit(&mut self, from: usize, parts: &[Part]) -> usize {
            let mut at = from;
            for part in parts {
                match part {
                    Part::Plain => {
                        let b = self.block();
                        self.succs[at].push(b);
                        at = b;
                    }
                    Part::Diamond => {
                        let (t, e, j) = (self.block(), self.block(), self.block());
                        self.succs[at].extend([t, e]);
                        self.succs[t].push(j);
                        self.succs[e].push(j);
                        at = j;
                    }
                    Part::Loop { passes, body } => {
                        let h = self.block();
                        self.succs[at].push(h);
                        let end = self.emit(h, body);
                        let latch = self.block();
                        self.succs[end].push(latch);
                        let after = self.block();
                        self.succs[latch].extend([h, after]);
                        self.loops.push((h, latch, *passes));
                        at = after;
                    }
                }
            }
            at
        }

        /// Runs the program with every loop making its passes; how often each block ran.
        fn run(&self) -> Vec<u64> {
            let mut runs = vec![0u64; self.succs.len()];
            let mut count = vec![0u32; self.succs.len()];
            let mut at = 0;
            loop {
                runs[at] += 1;
                let next = match self.loops.iter().find(|(_, l, _)| *l == at) {
                    Some(&(h, _, passes)) => {
                        count[at] += 1;
                        if count[at] < passes {
                            h
                        } else {
                            count[at] = 0;
                            self.succs[at][1]
                        }
                    }
                    None => match self.succs[at].first() {
                        Some(&s) => s,
                        None => return runs,
                    },
                };
                at = next;
            }
        }

        /// The same program with its blocks renumbered (block 0 stays the entry).
        fn shuffled(&self, rng: &mut Rng) -> Built {
            let n = self.succs.len();
            let mut to: Vec<usize> = (0..n).collect();
            for i in (2..n).rev() {
                let j = 1 + rng.below(i as u64) as usize;
                to.swap(i, j);
            }
            let mut succs = vec![Vec::new(); n];
            for (b, ss) in self.succs.iter().enumerate() {
                succs[to[b]] = ss.iter().map(|&s| to[s]).collect();
            }
            let loops = self
                .loops
                .iter()
                .map(|&(h, l, p)| (to[h], to[l], p))
                .collect();
            Built { succs, loops }
        }
    }

    /// The property: on generated nests, every loop is found with its latch, and each
    /// header's chain product, the worst case and the sum over all loops equal what running
    /// the program with every loop at its cap counts.
    #[test]
    fn the_products_equal_a_brute_force_run() {
        let mut rng = Rng(0x9e37_79b9_7f4a_7c15);
        let mut nontrivial = 0;
        for case in 0..2000 {
            let mut built = Built::default();
            let entry = built.block();
            let end = built.emit(entry, &parts(&mut rng, 0));
            let exit = built.block();
            built.succs[end].push(exit);
            let built = built.shuffled(&mut rng);
            let runs = built.run();
            let passes = |h: usize| built.loops.iter().find(|l| l.0 == h).map(|l| l.2);
            let nest = find(&built.succs, |h, _| {
                Cap::Limited(passes(h).expect("a built loop"))
            });
            assert_eq!(nest.loops.len(), built.loops.len(), "case {case}");
            for (i, l) in nest.loops.iter().enumerate() {
                let (_, latch, _) = built.loops.iter().find(|b| b.0 == l.header).unwrap();
                assert_eq!(l.latches, [*latch], "case {case}");
                assert_eq!(
                    chain(&nest, i).value,
                    runs[l.header],
                    "case {case} header {}",
                    l.header
                );
            }
            let most = nest.loops.iter().map(|l| runs[l.header]).max().unwrap_or(0);
            let sum: u64 = nest.loops.iter().map(|l| runs[l.header]).sum();
            assert_eq!(worst_case(&nest).value, most, "case {case}");
            assert_eq!(all_loops(&nest).value, sum, "case {case}");
            if nest.loops.iter().any(|l| l.depth >= 2) {
                nontrivial += 1;
            }
        }
        // the generator does reach nests three deep
        assert!(nontrivial > 100, "{nontrivial}");
    }
}
