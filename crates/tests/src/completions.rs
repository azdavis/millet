//! Tests for completions.

use crate::check::{check, raw};

#[test]
fn smoke() {
  check(
    r"
val foo = 3

(**     vv undefined *)
val _ = aa
(**     ^ completions(with-std): foo *)
",
  );
}

#[test]
fn in_struct() {
  check(
    r#"
structure Foo = struct
  val bar = 3
  val quz = "hi"
end

(**          vvv expected a name *)
val _ = Foo. val
(**         ^ completions: bar, quz *)
"#,
  );
}

#[test]
fn nested() {
  check(
    r"
structure A = struct
  val x = 3
  structure B = struct
    val y = 4
  end
end

(**          vvv expected a name *)
val _ = A.B. val
(**         ^ completions: y *)
",
  );
}

#[test]
fn eof() {
  let sml = r"
val a = 1 and b = 2 and c = 3
(**     v completions(with-std): a, b, c *)
val _ = x";
  let opts = raw::Opts {
    std_basis: raw::StdBasis::Minimal,
    outcome: raw::Outcome::Pass,
    limit: raw::Limit::All,
    min_severity: diagnostic::Severity::Error,
    expected_input: raw::ExpectedInput::Good,
  };
  raw::get(raw::one_file_fs(sml), opts);
}

#[test]
fn in_path() {
  // the completions should be auto-narrowed to just `foo` by the editor
  check(
    r"
structure S = struct
  val foo = ()
  val bar = ()
end

(**     vvv undefined value: `f` *)
val _ = S.f
(**       ^ completions: foo, bar *)
",
  );
}

#[test]
fn open_in_struct() {
  check(
    r"
structure Int = struct
  val toString = fn _ => 1
  val fromString = fn _ => 2
end

structure S = struct
  open Int
(**       vvvv undefined value: `toSt` *)
  val f = toSt
(**       ^ completions(with-std): Int, toString, fromString *)
end
",
  );
}

#[test]
fn open_std_int_in_struct() {
  if raw::env_var_enabled("SKIP_FULL_STD_BASIS") {
    return;
  }
  let sml = r"
structure S = struct
  open Int
  val f = toSt
end
";
  let (input, _store) = crate::check::input::get(raw::one_file_fs(sml));
  let mut an =
    analysis::Analysis::new(analysis::StdBasis::full(), analysis::diagnostic::Options::default());
  _ = an.get_many(&input);
  let &path = input.sources.keys().next().unwrap();
  let items = an
    .completions(path.wrap(text_pos::PositionUtf16 { line: 3, col: 10 }))
    .expect("should have completions");
  assert!(items.iter().any(|x| x.label == "toString"));
}

#[test]
fn struct_body_bindings_and_order() {
  check(
    r"
val top = 1

structure S = struct
  val a = 2
(**       vv undefined value: `xx` *)
  val b = xx
(**       ^ completions(with-std): top, a *)
  val c = 3
end
",
  );
}

#[test]
fn struct_with_opaque_ascription() {
  check(
    r"
structure A = struct
  val helper = 1
end

structure S :> sig end = struct
  open A
  val priv = 2
(**       vv undefined value: `xx` *)
  val _ = xx
(**       ^ completions(with-std): A, helper, priv *)
end

(**     vvv undefined value: `y` *)
val _ = S.y
(**       ^ completions: <none> *)
",
  );
}

#[test]
fn nested_struct_body() {
  check(
    r"
structure Outer = struct
  val a = 1
  structure Inner = struct
    val b = 2
(**         vv undefined value: `xx` *)
    val c = xx
(**         ^ completions(with-std): a, b *)
  end
(**       vv undefined value: `yy` *)
  val d = yy
(**       ^ completions(with-std): a, Inner *)
end
",
  );
}

#[test]
fn struct_dot_inside_struct() {
  check(
    r"
structure S = struct
  structure Inner = struct
    val bar = 1
    val quz = 2
  end
  val _ = Inner.
(**             ^ completions: bar, quz *)
end
(** + expected a name *)
",
  );
}

#[test]
fn functor_body() {
  check(
    r"
signature SIG = sig
  val foo : int
  val bar : string
end

functor F(X : SIG) = struct
(**       vvv undefined value: `f` *)
  val a = X.f
(**         ^ completions: foo, bar *)
  open X
(**       vv undefined value: `bb` *)
  val c = bb
(**       ^ completions(with-std): X, a, foo, bar *)
end
",
  );
}

#[test]
fn functor_sugared_body() {
  check(
    r"
functor F(val foo : int; structure A : sig val x : int end) = struct
(**       vv undefined value: `bb` *)
  val y = bb
(**       ^ completions(with-std): foo, A *)
(**       vvv undefined value: `z` *)
  val _ = A.z
(**         ^ completions: x *)
end
",
  );
}

#[test]
fn local_in_struct() {
  check(
    r"
structure S = struct
  local
    val secret = 1
  in
(**           vv undefined value: `xx` *)
    val pub = xx
(**           ^ completions(with-std): secret *)
  end
(**       vv undefined value: `yy` *)
  val _ = yy
(**       ^ completions(with-std): pub *)
end
",
  );
}

#[test]
fn let_str_exp() {
  check(
    r"
structure S =
  let
    val helper = 1
  in
    struct
(**           vv undefined value: `xx` *)
      val _ = xx
(**           ^ completions(with-std): helper *)
    end
  end
",
  );
}

#[test]
fn let_and_fun_in_struct() {
  check(
    r"
structure S = struct
  val a = 1
  fun f x y : int =
    let
      val z = 2
    in
(**   vv undefined value: `ww` *)
      ww
(**   ^ completions(with-std): a, f, x, y, z *)
    end
end
",
  );
}

#[test]
fn shadowing_in_struct() {
  check(
    r"
structure A = struct
  val outer = 1
end

structure S = struct
  structure A = struct
    val inner = 2
  end
(**       vvv undefined value: `x` *)
  val _ = A.x
(**         ^ completions: inner *)
end
",
  );
}

#[test]
fn type_and_open_completions_in_struct() {
  check(
    r"
structure A = struct
  structure Sub = struct end
  type t = int
  val v = 1
end

structure S = struct
(**       vvv undefined type: `u` *)
  val _ : A.u = 1
(**         ^ completions: Sub, t *)
(**    vvv undefined structure: `X` *)
  open A.X
(**      ^ completions: Sub *)
end
",
  );
}

#[test]
fn shadow_val_detail_and_no_duplicates() {
  let sml = r#"
val x = 1
structure S = struct
  val x = "hi"
  val _ = x
end
"#;
  let (input, _store) = crate::check::input::get(raw::one_file_fs(sml));
  let mut an = analysis::Analysis::new(
    analysis::StdBasis::minimal(),
    analysis::diagnostic::Options::default(),
  );
  _ = an.get_many(&input);
  let &path = input.sources.keys().next().unwrap();
  let items = an
    .completions(path.wrap(text_pos::PositionUtf16 { line: 4, col: 10 }))
    .expect("should have completions");
  let xs: Vec<_> = items.iter().filter(|item| item.label == "x").collect();
  assert_eq!(xs.len(), 1);
  assert_eq!(xs[0].detail.as_deref(), Some("string"));
}

#[test]
fn mid_path_completion() {
  check(
    r"
structure A = struct
  structure B = struct
    val y = 1
  end
  val x = 2
end

val _ = A.B.y
(**       ^ completions: B, x *)
",
  );
}
