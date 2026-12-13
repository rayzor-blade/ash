//! The order the LLVM entries for a function's re-tier exits are built in.
//!
//! Each entry is a whole LLVM module, and they are built one after another on the promoter
//! while it holds the LLVM lock, so the order is how long the first entry a running frame can
//! use has to wait. An exit that sits in the body of a Cranelift OSR entry is reachable by a
//! frame that is running now. An exit in a whole-function body is reachable only by a new
//! call, which a function entered once never makes. Among the first kind the loop that turned
//! hot first comes first, because the frame entered that one.

/// The indices of `pcs` in the order to build them. `staged` says whether a Cranelift OSR
/// entry exists for a header; `hot` lists the probed hot headers, earliest first.
pub(super) fn build_order(
    pcs: &[usize],
    staged: impl Fn(usize) -> bool,
    hot: &[usize],
) -> Vec<usize> {
    let rank = |pc: usize| hot.iter().position(|&h| h == pc).unwrap_or(usize::MAX);
    let mut order: Vec<usize> = (0..pcs.len()).collect();
    // A stable sort: exits with the same key keep the order they were registered in.
    order.sort_by_key(|&i| {
        let pc = pcs[i];
        if staged(pc) { (0, rank(pc)) } else { (1, 0) }
    });
    order
}

#[cfg(test)]
mod tests {
    use super::*;

    fn pcs_in_order(pcs: &[usize], order: &[usize]) -> Vec<usize> {
        order.iter().map(|&i| pcs[i]).collect()
    }

    #[test]
    fn the_exit_of_the_entered_loop_is_built_first() {
        // Registered as the whole-function body and then the OSR entries asked for them.
        let pcs = [3, 10, 19, 47, 80, 151, 35];
        let staged = [151, 35, 32, 133];
        let hot = [47, 75, 80, 151, 35, 32, 133];
        let order = build_order(&pcs, |pc| staged.contains(&pc), &hot);
        assert_eq!(pcs_in_order(&pcs, &order), [151, 35, 3, 10, 19, 47, 80]);
    }

    #[test]
    fn without_an_entry_the_registration_order_stands() {
        let pcs = [3, 10, 19];
        let order = build_order(&pcs, |_| false, &[10, 3]);
        assert_eq!(order, [0, 1, 2]);
    }

    #[test]
    fn a_staged_loop_never_probed_comes_after_the_probed_ones() {
        let pcs = [40, 20, 60];
        let order = build_order(&pcs, |_| true, &[60]);
        assert_eq!(pcs_in_order(&pcs, &order), [60, 40, 20]);
    }
}
