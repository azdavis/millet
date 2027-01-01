//! Checking expressions.

use std::collections::BTreeSet;

use crate::error::{AppendArg, ErrorKind};
use crate::get_env::{get_env_raw, get_val_info};
use crate::info::TyEntry;
use crate::util::record;
use crate::{config::Cfg, pat_match::Pat};
use crate::{dec, pat, st::St, ty, unify::unify};
use sml_statics_types::env::{Cx, Env};
use sml_statics_types::sym::{Sym, SymsMarker};
use sml_statics_types::ty::{Generalizable, RecordData, Ty, TyData, TyScheme, TyVarKind, Tys};
use sml_statics_types::util::{get_scon, instantiate};
use sml_statics_types::{def, info::ValEnv, item::Item, mode::Mode};

pub(crate) fn get_and_check_ty_escape(
  st: &mut St<'_>,
  cfg: Cfg,
  cx: &Cx,
  marker: SymsMarker,
  ars: &sml_hir::Arenas,
  exp: sml_hir::ExpIdx,
) -> Ty {
  let ret = get(st, cfg, cx, ars, exp);
  if let (Some(exp), Some(ty)) = (exp, ty_escape(&st.syms_tys.tys, cx, marker, ret)) {
    st.err(exp, ErrorKind::TyEscape(ty));
  }
  ret
}

fn get(st: &mut St<'_>, cfg: Cfg, cx: &Cx, ars: &sml_hir::Arenas, exp: sml_hir::ExpIdx) -> Ty {
  let Some(exp) = exp else { return Ty::NONE };
  st.record_scope(exp);
  // NOTE: do not early return, since we add to the Info at the bottom.
  let mut ty_scheme = None::<TyScheme>;
  let ret = match &ars.exp[exp] {
    sml_hir::Exp::Hole => {
      let mv = st.syms_tys.tys.meta_var(Generalizable::Always, TyVarKind::Regular);
      st.err(exp, ErrorKind::ExpHole(mv));
      mv
    }
    // @def(1)
    sml_hir::Exp::SCon(scon) => get_scon(st.syms_tys, Generalizable::Always, scon, exp.into()),
    // @def(2)
    sml_hir::Exp::Path(path) => {
      let val_info = get_val_info(&cx.env, path);
      for e in val_info.disallow {
        st.err(exp, e.into());
      }
      match val_info.val {
        Err(e) => {
          st.err(exp, e.into());
          Ty::NONE
        }
        Ok(val_info) => {
          if let Some(d) = &val_info.disallow {
            st.err(exp, ErrorKind::Disallowed(Item::Val, d.clone(), path.last().clone()));
          }
          if let Mode::Dynamics = st.info.mode {
            assert!(st.exp_id_statuses.insert(exp, val_info.id_status).is_none());
          }
          ty_scheme = Some(val_info.ty_scheme.clone());
          for &def in &val_info.defs {
            if let def::Def::Path(_, idx) = def {
              st.mark_used(idx);
            }
          }
          st.info.entries.defs.exp.insert(exp, val_info.defs.clone());
          instantiate(&mut st.syms_tys.tys, Generalizable::Always, &val_info.ty_scheme)
        }
      }
    }
    // @def(3)
    sml_hir::Exp::Record(new_rows, update) => {
      let mut rows = RecordData::new();
      if let Some(u) = update {
        let ty = get(st, cfg, cx, ars, u.orig);
        if let TyData::Record(orig_rows) = st.syms_tys.tys.data(ty) {
          rows = orig_rows;
        } else {
          st.err(exp, ErrorKind::RecordUpdateNotRecord(ty));
        }
      }
      let new_rows = record(st, exp.into(), new_rows, |st, _, exp| get(st, cfg, cx, ars, exp));
      if rows.is_empty() {
        rows = new_rows;
      } else {
        let mut bad = false;
        for (lab, &new_ty) in &new_rows {
          match rows.get_mut(lab) {
            Some(ty) => *ty = new_ty,
            None => bad = true,
          }
        }
        if bad {
          let want: BTreeSet<_> = rows.keys().cloned().collect();
          let got: BTreeSet<_> = new_rows.into_keys().collect();
          st.err(exp, ErrorKind::RecordUpdateExtraRows(want, got));
        }
      }
      st.syms_tys.tys.record(rows)
    }
    // @def(4)
    sml_hir::Exp::Let(dec, inner) => {
      let mut let_env = Env::default();
      dec::get(st, cfg, cx, ars, &mut let_env, dec);
      let saved_scope = st.cur_scope();
      st.push_scope(&let_env);
      let mut cx = cx.clone();
      cx.env.append(&mut let_env);
      let ret = get(st, cfg, &cx, ars, *inner);
      st.set_scope(saved_scope);
      ret
    }
    // @def(8)
    sml_hir::Exp::App(func, argument) => {
      if let Some(ek) = lint_app(cx, ars, *func, *argument) {
        st.err(exp, ek);
      }
      let func_ty = get(st, cfg, cx, ars, *func);
      let arg_ty = get(st, cfg, cx, ars, *argument);
      // we could use the `_` case always, but it's slightly nicer if we know the function is
      // already a function type to just unify the parameter with the argument.
      match st.syms_tys.tys.data(func_ty) {
        TyData::Fn(data) => {
          unify(st, argument.unwrap_or(exp).into(), data.param, arg_ty);
          data.res
        }
        _ => {
          let ret = st.syms_tys.tys.meta_var(Generalizable::Always, TyVarKind::Regular);
          if let Some(notes) = &mut st.syms_tys.notes {
            notes.introduce(ret, exp.into());
          }
          let got = st.syms_tys.tys.fun(arg_ty, ret);
          unify(st, func.unwrap_or(exp).into(), func_ty, got);
          ret
        }
      }
    }
    // @def(10)
    sml_hir::Exp::Handle(inner, matcher) => {
      if !maybe_effectful(ars, *inner) {
        st.err(exp, ErrorKind::UnreachableHandle);
      }
      let exp_ty = get(st, cfg, cx, ars, *inner);
      let (pats, param, res) = get_matcher(st, exp.into(), cfg, cx, ars, matcher);
      let idx = inner.unwrap_or(exp);
      unify(st, idx.into(), Ty::EXN, param);
      unify(st, idx.into(), exp_ty, res);
      st.insert_handle(idx.into(), pats, param);
      exp_ty
    }
    // @def(11)
    sml_hir::Exp::Raise(inner) => {
      let got = get(st, cfg, cx, ars, *inner);
      unify(st, inner.unwrap_or(exp).into(), Ty::EXN, got);
      let ret = st.syms_tys.tys.meta_var(Generalizable::Always, TyVarKind::Regular);
      if let Some(notes) = &mut st.syms_tys.notes {
        notes.introduce(ret, exp.into());
      }
      ret
    }
    // @def(12)
    sml_hir::Exp::Fn(matcher, flavor) => {
      let (pats, param, res) = get_matcher(st, exp.into(), cfg, cx, ars, matcher);
      if let TyData::Con(data) = st.syms_tys.tys.data(param)
        && data.sym == Sym::BOOL
      {
        assert!(data.args.is_empty(), "bool should have no ty args");
        if matches!(flavor, sml_hir::FnFlavor::Case) {
          st.err(exp, ErrorKind::BoolCase);
        }
      }
      let eta_reduce = lint_eta_reduce(cx, ars, *flavor, matcher);
      st.insert_case(exp, pats, param, eta_reduce);
      st.syms_tys.tys.fun(param, res)
    }
    // @def(9)
    sml_hir::Exp::Typed(inner, want, _) => {
      let got = get(st, cfg, cx, ars, *inner);
      let want = ty::get(st, cx, ars, ty::Mode::Regular, *want);
      unify(st, exp.into(), want, got);
      want
    }
    // Successor ML extension
    sml_hir::Exp::Vector(exps) => {
      let ty = st.syms_tys.tys.meta_var(Generalizable::Always, TyVarKind::Regular);
      if let Some(notes) = &mut st.syms_tys.notes {
        notes.introduce(ty, exp.into());
      }
      for &inner in exps {
        let inner_ty = get(st, cfg, cx, ars, inner);
        unify(st, inner.unwrap_or(exp).into(), ty, inner_ty);
      }
      st.syms_tys.tys.con(vec![ty], Sym::VECTOR)
    }
  };
  st.info.entries.tys.exp.insert(exp, TyEntry::new(ret, ty_scheme));
  ret
}

fn lint_eta_reduce(
  cx: &Cx,
  ars: &sml_hir::Arenas,
  flavor: sml_hir::FnFlavor,
  matcher: &[sml_hir::Arm],
) -> Option<str_util::Name> {
  let (sml_hir::FnFlavor::Fn, &[fst]) = (flavor, matcher) else { return None };
  let pat = fst.pat?;
  let sml_hir::Pat::Con(path, None) = &ars.pat[pat] else { return None };
  if !path.prefix().is_empty() {
    return None;
  }
  let param_name = path.last();
  if !pat::val_info_for_var(cx.env.val_env.get(param_name)) {
    return None;
  }
  let exp = fst.exp?;
  let sml_hir::Exp::App(func, Some(argument)) = ars.exp[exp] else { return None };
  let sml_hir::Exp::Path(path) = &ars.exp[argument] else { return None };
  if !path.prefix().is_empty()
    || path.last() != param_name
    || maybe_contains_free_var(ars, func, param_name)
  {
    return None;
  }
  Some(param_name.clone())
}

fn maybe_contains_free_var(
  ars: &sml_hir::Arenas,
  exp: sml_hir::ExpIdx,
  name: &str_util::Name,
) -> bool {
  let Some(exp) = exp else { return false };
  match &ars.exp[exp] {
    // base cases
    sml_hir::Exp::Hole | sml_hir::Exp::SCon(_) => false,
    // these introduce new bindings, so let's be conservative
    sml_hir::Exp::Let(_, _) | sml_hir::Exp::Handle(_, _) | sml_hir::Exp::Fn(_, _) => true,
    // interesting case
    sml_hir::Exp::Path(path) => path.is_name(name),
    // recursive cases
    sml_hir::Exp::Record(rows, update) => {
      update.as_ref().is_some_and(|u| maybe_contains_free_var(ars, u.orig, name))
        || rows.iter().any(|&(_, exp)| maybe_contains_free_var(ars, exp, name))
    }
    sml_hir::Exp::App(func, argument) => {
      maybe_contains_free_var(ars, *func, name) || maybe_contains_free_var(ars, *argument, name)
    }
    sml_hir::Exp::Raise(exp) | sml_hir::Exp::Typed(exp, _, _) => {
      maybe_contains_free_var(ars, *exp, name)
    }
    sml_hir::Exp::Vector(exps) => exps.iter().any(|&exp| maybe_contains_free_var(ars, exp, name)),
  }
}

fn lint_app(
  cx: &Cx,
  ars: &sml_hir::Arenas,
  func: sml_hir::ExpIdx,
  argument: sml_hir::ExpIdx,
) -> Option<ErrorKind> {
  match &ars.exp[func?] {
    sml_hir::Exp::Path(path) => {
      let mut iter =
        get_env_raw(&cx.env, path.prefix()).ok()?.val_env.get(path.last())?.defs.iter();
      match iter.next()? {
        def::Def::Primitive(_) => {
          assert!(iter.next().is_none(), "primitives should have exactly one def");
          match path.last().as_str() {
            "=" | "<>" => lint_eq(cx, ars, argument),
            "use" => {
              let file_name = argument.and_then(|arg| match &ars.exp[arg] {
                sml_hir::Exp::SCon(sml_hir::SCon::String(s)) => Some(s.clone()),
                _ => None,
              });
              Some(ErrorKind::Use(file_name))
            }
            _ => None,
          }
        }
        def::Def::Path(def::Path::BuiltinLib("std_basis/list.sml"), _) => {
          if path.last().as_str() == "@" { lint_append(ars, argument) } else { None }
        }
        def::Def::Path(_, _) => None,
      }
    }
    sml_hir::Exp::Fn(_, sml_hir::FnFlavor::Fn) => Some(ErrorKind::AppFn),
    _ => None,
  }
}

type SomeExpIdx = sml_hir::la_arena::Idx<sml_hir::Exp>;

fn get_pair(ars: &sml_hir::Arenas, idx: SomeExpIdx) -> Option<[SomeExpIdx; 2]> {
  if let sml_hir::Exp::Record(rows, None) = &ars.exp[idx]
    && let &[(sml_hir::Lab::Num(1), a), (sml_hir::Lab::Num(2), b)] = rows.as_slice()
  {
    Some([a?, b?])
  } else {
    None
  }
}

/// not just for `=` but also `<>`.
fn lint_eq(cx: &Cx, ars: &sml_hir::Arenas, argument: sml_hir::ExpIdx) -> Option<ErrorKind> {
  get_pair(ars, argument?)?.into_iter().find_map(|argument| {
    let sml_hir::Exp::Path(path) = &ars.exp[argument] else { return None };
    let vi = get_env_raw(&cx.env, path.prefix()).ok()?.val_env.get(path.last())?;
    match vi.defs.iter().next()? {
      def::Def::Path(def::Path::BuiltinLib(_), _) | def::Def::Primitive(_) => {}
      def::Def::Path(def::Path::Regular(_), _) => return None,
    }
    match path.last().as_str() {
      "NONE" | "nil" | "true" | "false" => Some(ErrorKind::InvalidEq(path.last().clone())),
      _ => None,
    }
  })
}

fn lint_append(ars: &sml_hir::Arenas, argument: sml_hir::ExpIdx) -> Option<ErrorKind> {
  let [lhs, rhs] = get_pair(ars, argument?)?;
  if let sml_hir::Exp::Path(p) = &ars.exp[rhs]
    && p.last().as_str() == "nil"
  {
    return Some(ErrorKind::InvalidAppend(AppendArg::Empty));
  }
  let (func, argument) = match ars.exp[lhs] {
    sml_hir::Exp::App(a, b) => (a?, b?),
    sml_hir::Exp::Path(ref p) => {
      return (p.last().as_str() == "nil").then_some(ErrorKind::InvalidAppend(AppendArg::Empty));
    }
    _ => return None,
  };
  match &ars.exp[func] {
    sml_hir::Exp::Path(p) => {
      if p.last().as_str() != "::" {
        return None;
      }
    }
    _ => return None,
  }
  let [_, rhs] = get_pair(ars, argument)?;
  if let sml_hir::Exp::Path(p) = &ars.exp[rhs]
    && p.last().as_str() == "nil"
  {
    return Some(ErrorKind::InvalidAppend(AppendArg::Singleton));
  }
  None
}

pub(crate) fn maybe_effectful(ars: &sml_hir::Arenas, exp: sml_hir::ExpIdx) -> bool {
  let Some(exp) = exp else { return true };
  match &ars.exp[exp] {
    sml_hir::Exp::SCon(_) | sml_hir::Exp::Path(_) | sml_hir::Exp::Fn(_, _) => false,
    sml_hir::Exp::Record(rows, _) => rows.iter().any(|&(_, exp)| maybe_effectful(ars, exp)),
    sml_hir::Exp::Typed(exp, _, _) => maybe_effectful(ars, *exp),
    sml_hir::Exp::Let(dec, exp) => dec::maybe_effectful(ars, dec) || maybe_effectful(ars, *exp),
    sml_hir::Exp::Hole
    | sml_hir::Exp::App(_, _)
    | sml_hir::Exp::Handle(_, _)
    | sml_hir::Exp::Raise(_) => true,
    sml_hir::Exp::Vector(exps) => exps.iter().any(|&exp| maybe_effectful(ars, exp)),
  }
}

/// @def(13)
fn get_matcher(
  st: &mut St<'_>,
  idx: sml_hir::Idx,
  cfg: Cfg,
  cx: &Cx,
  ars: &sml_hir::Arenas,
  matcher: &[sml_hir::Arm],
) -> (Vec<Pat>, Ty, Ty) {
  let param_ty = st.syms_tys.tys.meta_var(Generalizable::Always, TyVarKind::Regular);
  let res_ty = st.syms_tys.tys.meta_var(Generalizable::Always, TyVarKind::Regular);
  if let Some(notes) = &mut st.syms_tys.notes {
    notes.introduce(param_ty, idx);
    notes.introduce(res_ty, idx);
  }
  let mut pats = Vec::<Pat>::new();
  st.syms_tys.tys.inc_meta_var_rank();
  // @def(14)
  for arm in matcher {
    let mut ve = ValEnv::default();
    let cfg = pat::Cfg { inner: cfg, gz: Generalizable::Sometimes, rec: false };
    let (pm_pat, pat_ty) = pat::get(st, cfg, ars, cx, &mut ve, arm.pat);
    for (name, new_vi) in ve.iter() {
      let Some(old_vi) = cx.env.val_env.get(name) else { continue };
      let idx = arm.pat.map_or(idx, Into::into);
      st.insert_shadow(idx, name.clone(), old_vi.ty_scheme.clone(), new_vi.ty_scheme.clone());
    }
    let saved_scope = st.cur_scope();
    st.push_val_env(&ve);
    let mut cx = cx.clone();
    cx.env.val_env.append(&mut ve);
    let exp_ty = get(st, cfg.inner, &cx, ars, arm.exp);
    st.set_scope(saved_scope);
    unify(st, arm.pat.map_or(idx, Into::into), param_ty, pat_ty);
    unify(st, arm.exp.map_or(idx, Into::into), res_ty, exp_ty);
    pats.push(pm_pat);
  }
  st.syms_tys.tys.dec_meta_var_rank();
  (pats, param_ty, res_ty)
}

fn ty_escape(tys: &Tys, cx: &Cx, m: SymsMarker, ty: Ty) -> Option<Ty> {
  match tys.data(ty) {
    TyData::None | TyData::BoundVar(_) | TyData::UnsolvedMetaVar(_) => None,
    TyData::FixedVar(fv) => (!cx.fixed.contains_key(&fv.ty_var)).then_some(ty),
    TyData::Record(rows) => rows.values().find_map(|&ty| ty_escape(tys, cx, m, ty)),
    TyData::Con(data) => data
      .sym
      .generated_after(m)
      .then_some(ty)
      .or_else(|| data.args.iter().find_map(|&ty| ty_escape(tys, cx, m, ty))),
    TyData::Fn(data) => {
      ty_escape(tys, cx, m, data.param).or_else(|| ty_escape(tys, cx, m, data.res))
    }
  }
}
