//! The inliner's limits for the pipeline the walker and the tiers share.
//!
//! A callee bigger than [`INLINE_MAX_CALLEE`] instructions stays a call.
//! Copying it grows a loop-carrying caller before the walker has run it once,
//! and the walker lowers that body on the thread that is running the program.
//! Depth stays at the pass default: a recursive callee needs the second level.

use air::v2::passes::PassOptions;
use std::sync::OnceLock;

const INLINE_MAX_CALLEE: usize = 32;

/// Set the inliner's limits on `opts`. `ASH_AIR_INLINE_BUDGET=<callee>,<depth>,
/// <function>` replaces all three; it changes the code that is generated,
/// never the answer.
pub(super) fn apply(opts: &mut PassOptions) {
    let (callee, depth, function) = budget();
    opts.inline_max_callee = callee;
    opts.inline_max_depth = depth;
    opts.inline_max_function = function;
}

fn budget() -> (usize, usize, usize) {
    static CELL: OnceLock<(usize, usize, usize)> = OnceLock::new();
    *CELL.get_or_init(|| {
        let base = PassOptions::default();
        let default = (
            INLINE_MAX_CALLEE,
            base.inline_max_depth,
            base.inline_max_function,
        );
        match std::env::var("ASH_AIR_INLINE_BUDGET") {
            Ok(v) if !v.is_empty() => parse(&v).unwrap_or_else(|| {
                eprintln!(
                    "[air] ignoring ASH_AIR_INLINE_BUDGET='{v}' \
                     (expected <callee>,<depth>,<function>); using the default"
                );
                default
            }),
            _ => default,
        }
    })
}

fn parse(s: &str) -> Option<(usize, usize, usize)> {
    let mut parts = s.split(',').map(|p| p.trim().parse::<usize>());
    let callee = parts.next()?.ok()?;
    let depth = parts.next()?.ok()?;
    let function = parts.next()?.ok()?;
    parts.next().is_none().then_some((callee, depth, function))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn three_numbers_set_the_budget() {
        assert_eq!(parse("12,1,200"), Some((12, 1, 200)));
        assert_eq!(parse(" 24 , 2 , 400 "), Some((24, 2, 400)));
    }

    #[test]
    fn anything_else_is_refused() {
        assert_eq!(parse("12,1"), None);
        assert_eq!(parse("12,1,200,9"), None);
        assert_eq!(parse("a,b,c"), None);
        assert_eq!(parse("-1,2,3"), None);
        assert_eq!(parse(""), None);
    }

    #[test]
    fn the_budget_caps_the_callee_and_keeps_the_pass_depth() {
        if std::env::var_os("ASH_AIR_INLINE_BUDGET").is_some() {
            return;
        }
        let mut opts = PassOptions::default();
        apply(&mut opts);
        assert_eq!(opts.inline_max_callee, INLINE_MAX_CALLEE);
        assert!(opts.inline_max_callee < PassOptions::default().inline_max_callee);
        assert_eq!(
            opts.inline_max_depth, 2,
            "a recursive callee needs the second level"
        );
    }
}
