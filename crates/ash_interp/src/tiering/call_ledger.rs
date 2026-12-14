//! What the interpreter saw of each function's calls around the moment its compiled code
//! arrived.
//!
//! The interpreter counts every entry to a function it dispatches, whether the call then runs
//! interpreted or compiled. The count at the first compiled dispatch splits a function's calls
//! into those that ran interpreted before the code arrived and those the interpreter handed to
//! compiled code afterwards. A call made by compiled code is never seen, so the second number
//! is a lower bound on how much the compile was used.

#[derive(Clone, Copy)]
struct Landing {
    /// The function's entry count at the call that first dispatched compiled code.
    calls: u32,
    /// How many times the dispatched address changed after the first (a tier swap).
    swaps: u16,
}

#[derive(Default)]
pub(crate) struct CallLedger {
    landed: Vec<Option<Landing>>,
}

impl CallLedger {
    /// The interpreter dispatched compiled code for `findex`, at a new address, on its
    /// `calls`-th entry.
    pub(crate) fn note_code(&mut self, findex: usize, calls: u32) {
        if findex >= self.landed.len() {
            self.landed.resize(findex + 1, None);
        }
        match &mut self.landed[findex] {
            Some(l) => l.swaps = l.swaps.saturating_add(1),
            slot => *slot = Some(Landing { calls, swaps: 0 }),
        }
    }

    /// The ledger against the final per-function entry counts. `threshold` is the call count
    /// at which a function is first proposed for compiling.
    pub(crate) fn summary(&self, totals: &[u32], threshold: u64) -> CallSummary {
        let mut rows = Vec::new();
        let mut never_landed = Vec::new();
        for (findex, &total) in totals.iter().enumerate() {
            match self.landed.get(findex).copied().flatten() {
                Some(l) => {
                    let interpreted = l.calls.saturating_sub(1);
                    rows.push(CallRow {
                        findex,
                        interpreted,
                        compiled: total.saturating_sub(interpreted),
                        swaps: l.swaps,
                    });
                }
                None if u64::from(total) >= threshold => never_landed.push((findex, total)),
                None => {}
            }
        }
        CallSummary {
            rows,
            never_landed,
            threshold,
            called: totals.iter().filter(|&&c| c > 0).count(),
        }
    }
}

/// One function that received compiled code.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct CallRow {
    pub findex: usize,
    /// Calls that ran interpreted before the code arrived.
    pub interpreted: u32,
    /// Calls the interpreter dispatched to compiled code, the first included.
    pub compiled: u32,
    pub swaps: u16,
}

#[derive(Clone, Debug)]
pub struct CallSummary {
    pub rows: Vec<CallRow>,
    /// Functions that reached the threshold and never received code, with their calls.
    pub never_landed: Vec<(usize, u32)>,
    pub threshold: u64,
    /// Functions the interpreter entered at least once.
    pub called: usize,
}

impl CallSummary {
    /// Interpreted calls past the threshold, per function, ascending: the calls that ran
    /// interpreted while the compile was queued or running.
    pub fn waited(&self) -> Vec<u64> {
        let mut w: Vec<u64> = self
            .rows
            .iter()
            .map(|r| u64::from(r.interpreted).saturating_sub(self.threshold))
            .collect();
        w.sort_unstable();
        w
    }

    /// Lines for the end-of-run report. `detail` adds the functions that waited longest and the
    /// ones that never received code.
    pub fn render(&self, name: impl Fn(usize) -> String, detail: bool) -> Vec<String> {
        let waited = self.waited();
        // Nearest rank: the smallest value at least p% of the functions waited no longer than.
        let at = |p: usize| {
            let rank = (waited.len() * p).div_ceil(100).saturating_sub(1);
            waited.get(rank).copied().unwrap_or(0)
        };
        let idle = self.rows.iter().filter(|r| r.compiled <= 1).count();
        let mut out = vec![
            format!(
                "[tiered] calls: {} of {} entered functions received code; {} were dispatched to it once or never again",
                self.rows.len(),
                self.called,
                idle
            ),
            format!(
                "[tiered] calls: interpreted past the threshold ({}) before code arrived: total={} median={} p90={} max={}",
                self.threshold,
                waited.iter().sum::<u64>(),
                at(50),
                at(90),
                waited.last().copied().unwrap_or(0)
            ),
            format!(
                "[tiered] calls: dispatched to compiled code: total={} (calls made by compiled code are not seen)",
                self.rows.iter().map(|r| u64::from(r.compiled)).sum::<u64>()
            ),
            format!(
                "[tiered] calls: {} functions reached the threshold and never received code",
                self.never_landed.len()
            ),
        ];
        if detail {
            let mut by_wait: Vec<&CallRow> = self.rows.iter().collect();
            by_wait.sort_by_key(|r| std::cmp::Reverse(r.interpreted));
            for r in by_wait.iter().take(24) {
                out.push(format!(
                    "[tiered]   findex={:<6} name={:<28} interpreted={} compiled={} swaps={}",
                    r.findex,
                    name(r.findex),
                    r.interpreted,
                    r.compiled,
                    r.swaps
                ));
            }
            let mut stuck = self.never_landed.clone();
            stuck.sort_by_key(|&(_, c)| std::cmp::Reverse(c));
            for (findex, calls) in stuck.iter().take(12) {
                out.push(format!(
                    "[tiered]   findex={findex:<6} name={:<28} never received code, calls={calls}",
                    name(*findex)
                ));
            }
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn calls_split_at_the_first_compiled_dispatch() {
        let mut l = CallLedger::default();
        l.note_code(2, 31);
        let s = l.summary(&[0, 5, 100], 10);
        assert_eq!(
            s.rows,
            vec![CallRow {
                findex: 2,
                interpreted: 30,
                compiled: 70,
                swaps: 0
            }]
        );
        assert_eq!(s.called, 2);
    }

    #[test]
    fn a_later_address_change_is_a_swap_and_leaves_the_split_alone() {
        let mut l = CallLedger::default();
        l.note_code(0, 11);
        l.note_code(0, 400);
        l.note_code(0, 900);
        let s = l.summary(&[1_000], 10);
        assert_eq!(s.rows[0].interpreted, 10);
        assert_eq!(s.rows[0].swaps, 2);
    }

    #[test]
    fn a_function_over_the_threshold_with_no_code_is_listed_apart() {
        let l = CallLedger::default();
        let s = l.summary(&[3, 10, 50], 10);
        assert!(s.rows.is_empty());
        assert_eq!(s.never_landed, vec![(1, 10), (2, 50)]);
    }

    #[test]
    fn the_wait_is_the_interpreted_calls_past_the_threshold() {
        let mut l = CallLedger::default();
        l.note_code(0, 11);
        l.note_code(1, 61);
        l.note_code(2, 6);
        let s = l.summary(&[100, 100, 100], 10);
        assert_eq!(s.waited(), vec![0, 0, 50]);
        let lines = s.render(|f| format!("f{f}"), false);
        assert!(
            lines[1].contains("total=50 median=0 p90=50 max=50"),
            "{}",
            lines[1]
        );
    }

    #[test]
    fn a_function_dispatched_once_is_counted_idle() {
        let mut l = CallLedger::default();
        l.note_code(0, 11);
        l.note_code(1, 11);
        let s = l.summary(&[11, 50], 10);
        let lines = s.render(|f| format!("f{f}"), true);
        assert!(
            lines[0].starts_with("[tiered] calls: 2 of 2 entered"),
            "{}",
            lines[0]
        );
        assert!(lines[0].contains("1 were dispatched"), "{}", lines[0]);
        assert!(
            lines
                .iter()
                .any(|l| l.contains("findex=1") && l.contains("compiled=40"))
        );
    }
}
