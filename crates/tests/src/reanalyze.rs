//! Analyzing more than once with the same `Analysis`, as the language server does on every change.

use crate::check::{input, raw};

const PROGRAM: &str = r"
datatype t = A | B of int
structure S = struct
  datatype u = C of t
  exception E
end
signature SIG = sig type v end
functor F (X : SIG) = struct datatype w = D of X.v end
structure R = F (struct type v = S.u end)
val x = (R.D (S.C A), [1, 2, 3])
";

#[test]
fn syms_do_not_accumulate() {
  let (inp, _) = input::get(raw::one_file_fs(PROGRAM));
  assert!(inp.errors.is_empty());
  let std_basis = analysis::StdBasis::minimal();
  let mut an = analysis::Analysis::new(std_basis, analysis::diagnostic::Options::default());
  let basis_only = an.syms_len();
  let errors = an.get_many(&inp);
  assert!(errors.values().all(Vec::is_empty), "{errors:?}");
  let after_first = an.syms_len();
  assert!(after_first > basis_only, "the program should generate syms");
  for _ in 0..3 {
    let errors = an.get_many(&inp);
    assert!(errors.values().all(Vec::is_empty), "{errors:?}");
    assert_eq!(an.syms_len(), after_first);
  }
}

#[test]
fn same_diagnostics_each_time() {
  let (inp, _) = input::get(raw::one_file_fs("val x: int = \"hi\"\nval y = z\n"));
  let std_basis = analysis::StdBasis::minimal();
  let mut an = analysis::Analysis::new(std_basis, analysis::diagnostic::Options::default());
  let show = |an: &mut analysis::Analysis| {
    let mut ds: Vec<_> = an
      .get_many(&inp)
      .into_values()
      .flatten()
      .map(|d| (d.range.start.line, d.range.start.col, d.code.to_string(), d.message))
      .collect();
    ds.sort();
    ds
  };
  let first = show(&mut an);
  assert_eq!(first.len(), 2, "{first:?}");
  for _ in 0..3 {
    assert_eq!(show(&mut an), first);
  }
}
