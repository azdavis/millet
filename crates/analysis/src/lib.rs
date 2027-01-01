//! The unification of all the passes into a single high-level API.

pub mod diagnostic;

mod matcher;
mod source_files;

use fast_hash::FxHashSet;
use paths::{PathId, PathMap, WithPath};
use sml_statics_types::{def, env::Env};
use sml_syntax::ast::{self, AstNode as _, SyntaxNodePtr};
use sml_syntax::kind::SyntaxKind;
use std::process::{Command, Stdio};
use std::{error::Error, fmt, io::Write as _};
use text_pos::{PositionDb, PositionUtf16, RangeUtf16};
use text_size_util::TextRange;

pub use mlb_statics::StdBasis;

/// The url to go to for information about diagnostics.
pub const URL: &str = "https://github.com/azdavis/millet/blob/main/docs/diagnostics";

const DOC_SEPARATOR: &str = "\n\n---\n\n";

/// Performs analysis.
#[derive(Debug)]
pub struct Analysis {
  std_basis: StdBasis,
  diagnostics_options: diagnostic::Options,
  source_files: PathMap<mlb_statics::SourceFile>,
  syms_tys: sml_statics_types::St,
}

impl Analysis {
  /// Returns a new `Analysis`.
  #[must_use]
  pub fn new(mut std_basis: StdBasis, diagnostics_options: diagnostic::Options) -> Self {
    if diagnostics_options.unify_extra_help {
      std_basis.add_notes();
    }
    Self {
      syms_tys: std_basis.syms_tys().clone(),
      std_basis,
      diagnostics_options,
      source_files: PathMap::default(),
    }
  }

  /// Given information about many interdependent source files and their groupings, returns a
  /// mapping from source paths to diagnostics.
  pub fn get_many(
    &mut self,
    input: &input::Input,
  ) -> PathMap<Vec<diagnostic::Diagnostic<text_pos::RangeUtf16>>> {
    self.get_many_impl(input, text_pos::PositionDb::range_utf16)
  }

  /// Given information about many interdependent source files and their groupings, returns a
  /// mapping from source paths to diagnostics.
  pub fn get_many_text_range(
    &mut self,
    input: &input::Input,
  ) -> PathMap<Vec<diagnostic::Diagnostic<TextRange>>> {
    self.get_many_impl(input, |_, b| Some(b))
  }

  fn get_many_impl<F, R>(
    &mut self,
    input: &input::Input,
    f: F,
  ) -> PathMap<Vec<diagnostic::Diagnostic<R>>>
  where
    F: Fn(&text_pos::PositionDb, text_size_util::TextRange) -> Option<R>,
  {
    // every source file is checked again from scratch below, so nothing from the previous run is
    // referred to any more. start from the std basis's syms and tys again, else each run adds its
    // syms and tys on top of those of all the runs before it, and memory grows without bound.
    self.syms_tys.clone_from(self.std_basis.syms_tys());
    let mut basis = self.std_basis.basis().clone();
    for path in &input.lang.val {
      // TODO do not ignore failed disallow
      _ = basis.disallow_val(path);
    }
    for path in &input.lang.structure {
      // TODO do not ignore failed disallow
      _ = basis.disallow_str(path);
    }
    let groups: paths::PathMap<_> =
      input.groups.iter().map(|(&path, group)| (path, &group.bas_dec)).collect();
    let res = elapsed::log("mlb_statics::get", || {
      mlb_statics::get(
        &mut self.syms_tys,
        &input.lang,
        &basis,
        &input.sources,
        &groups,
        &input.root_group_paths,
      )
    });
    self.source_files = res.source_files;
    std::iter::empty()
      .chain(res.mlb_errors.into_iter().filter_map(|err| {
        let path = err.path();
        let group = input.groups.get(&path).expect("should have a group for path");
        let err = diagnostic::Diagnostic {
          range: f(&group.pos_db, err.range())?,
          message: err.to_string(),
          code: err.code(),
          severity: err.severity(),
          more_info: Vec::new(),
        };
        Some((path, vec![err]))
      }))
      .chain(self.source_files.iter().map(|(&path, file)| {
        let ds = diagnostic::source_file(file, &self.syms_tys, self.diagnostics_options, &f);
        (path, ds)
      }))
      .map(|(p, ds)| {
        let iter = ds.into_iter().filter_map(|mut d| {
          match input.severities.get(&d.code) {
            Some(&Some(sev)) => d.severity = sev,
            Some(None) => return None,
            None => {}
          }
          Some(d)
        });
        (p, iter.collect())
      })
      .collect()
  }

  /// Returns the number of syms (generated types) currently stored.
  ///
  /// Analyzing the same input again must not change this.
  #[must_use]
  pub fn syms_len(&self) -> usize {
    self.syms_tys.syms.iter_syms().count()
  }

  /// Update only the give path to have the new text, not recalculating diagnostics or anything in
  /// any other paths.
  ///
  /// # Panics
  ///
  /// If we couldn't find the source file for this path.
  pub fn update_one(&mut self, input: &input::Input, path: paths::PathId) {
    let source_file = self.source_files.get_mut(&path).expect("should have a source file for path");
    let contents = input.sources.get(&path).expect("should have source for path");
    mlb_statics::update_one(&mut self.syms_tys, &input.lang, source_file, path, contents);
  }

  /// Returns a Markdown string with information about this position.
  #[must_use]
  pub fn get_md(&self, pos: WithPath<PositionUtf16>, token: bool) -> Option<(String, RangeUtf16)> {
    let ft = source_files::file_and_token(&self.source_files, pos)?;
    let mut parts = Vec::<&str>::new();
    let ty_md: Option<String>;
    let range = match ft.get_ptr_and_idx() {
      Some((ptr, idx)) => {
        ty_md = ft.file.info.get_ty_md(&self.syms_tys, idx, self.diagnostics_options.lines);
        parts.extend(ty_md.as_deref());
        let this = def::Def::Path(def::Path::Regular(pos.path), idx);
        parts.extend(self.get_doc(this));
        let defs = ft.file.info.get_defs(idx);
        parts.extend(defs.into_iter().flatten().filter_map(|&def| self.get_doc(def)));
        ptr.text_range()
      }
      None => ft.token.text_range(),
    };
    if token {
      parts.extend(ft.token.kind().token_doc());
    }
    if parts.is_empty() {
      return None;
    }
    let range = ft.file.syntax.pos_db.range_utf16(range)?;
    Some((parts.join(DOC_SEPARATOR), range))
  }

  fn get_doc(&self, def: def::Def) -> Option<&str> {
    match def {
      def::Def::Path(path, idx) => {
        let info = match path {
          def::Path::Regular(path) => &self.source_files.get(&path)?.info,
          def::Path::BuiltinLib(name) => self.std_basis.get_info(name)?,
        };
        info.get_doc(idx)
      }
      def::Def::Primitive(prim) => Some(prim.doc()),
    }
  }

  /// Returns the range of the definition of the item at this position.
  #[must_use]
  pub fn get_defs(&self, pos: WithPath<PositionUtf16>) -> Option<Vec<WithPath<RangeUtf16>>> {
    let ft = source_files::file_and_token(&self.source_files, pos)?;
    let (_, idx) = ft.get_ptr_and_idx()?;
    let iter = ft
      .file
      .info
      .get_defs(idx)
      .into_iter()
      .flatten()
      .filter_map(|def| source_files::path_and_range(&self.source_files, def.to_regular_idx()?));
    Some(iter.collect())
  }

  /// Returns the ranges of the definitions of the types involved in the type of the item at this
  /// position.
  #[must_use]
  pub fn get_ty_defs(&self, pos: WithPath<PositionUtf16>) -> Option<Vec<WithPath<RangeUtf16>>> {
    let ft = source_files::file_and_token(&self.source_files, pos)?;
    let (_, idx) = ft.get_ptr_and_idx()?;
    let iter = ft
      .file
      .info
      .get_ty_defs(&self.syms_tys, idx)?
      .into_iter()
      .filter_map(|def| source_files::path_and_range(&self.source_files, def.to_regular_idx()?));
    Some(iter.collect())
  }

  /// Given a position on a `case` expression, return the code and its range to fill the case with
  /// all of the variants of the head's type.
  #[must_use]
  pub fn fill_case(&self, pos: WithPath<PositionUtf16>) -> Option<(RangeUtf16, String)> {
    let ft = source_files::file_and_token(&self.source_files, pos)?;
    let (ptr, _) = ft.get_ptr_and_idx()?;
    let ptr = ptr.cast::<ast::CaseExp>()?;
    let case = ptr.to_node(ft.file.syntax.parse.root.syntax());
    let range = TextRange::empty(case.syntax().text_range().end());
    let range = ft.file.syntax.pos_db.range_utf16(range)?;
    let head_ast = case.exp()?;
    let head_ptr = SyntaxNodePtr::new(head_ast.syntax());
    let head = ft.file.syntax.lower.ptrs.ast_to_hir(&head_ptr)?;
    let mut variants = ft.file.info.get_variants(&self.syms_tys, head)?;
    // not 100% accurate: could have false negatives because the con pat could be nested (e.g.
    // inside a typed pat), and false positives because there could be a variable named the same as
    // an actual con but not a con due to scoping. but should work for many cases.
    let con_names_already_present: FxHashSet<_> = case
      .matcher()
      .into_iter()
      .flat_map(|matcher| matcher.arms())
      .filter_map(|arm| match arm.pat()? {
        ast::Pat::ConPat(pat) => {
          let tok = pat.path()?.name_star_eq_dots().last()?.name_star_eq()?.token;
          Some(str_util::Name::new(tok.text()))
        }
        _ => None,
      })
      .collect();
    variants.retain(|(name, _)| !con_names_already_present.contains(name));
    let starting_bar = case.matcher().is_some_and(|x| x.arms().count() > 0);
    let case = matcher::display(starting_bar, &variants);
    Some((range, case.to_string()))
  }

  /// Format the given file, and return the end position of the file.
  ///
  /// # Errors
  ///
  /// When formatting the file failed.
  ///
  /// # Panics
  ///
  /// Upon internal error.
  pub fn format(
    &self,
    path: PathId,
    tab_size: u32,
  ) -> Result<(String, PositionUtf16), FormatError> {
    let file = self.source_files.get(&path).ok_or(FormatError::NoFile)?;
    let buf = match self.diagnostics_options.format {
      config::init::FormatEngine::None => return Err(FormatError::Disabled),
      config::init::FormatEngine::Naive => {
        sml_naive_fmt::get(&file.syntax.parse.root, tab_size).map_err(FormatError::NaiveFmt)?
      }
      config::init::FormatEngine::Smlfmt => {
        let contents = file.syntax.parse.root.syntax().to_string();
        let mut prog = Command::new("smlfmt")
          .stdin(Stdio::piped())
          .stdout(Stdio::piped())
          .spawn()
          .map_err(SmlfmtError::Spawn)?;
        let mut stdin = prog.stdin.take().unwrap();
        stdin.write_all(contents.as_bytes()).map_err(SmlfmtError::WriteAll)?;
        // explicitly drop to close it
        drop(stdin);
        let output = prog.wait_with_output().map_err(SmlfmtError::Wait)?;
        if !output.status.success() {
          return Err(SmlfmtError::Unsuccessful(output.stderr).into());
        }
        String::from_utf8(output.stdout).map_err(SmlfmtError::Utf8)?
      }
    };
    Ok((buf, file.syntax.pos_db.end_position_utf16()))
  }

  /// Returns the `PositionDb` for the source `path`.
  #[must_use]
  pub fn source_pos_db(&self, path: PathId) -> Option<&PositionDb> {
    Some(&self.source_files.get(&path)?.syntax.pos_db)
  }

  /// Returns the symbols for the file.
  #[must_use]
  pub fn document_symbols(&self, path: PathId) -> Option<Vec<DocumentSymbol>> {
    let file = self.source_files.get(&path)?;
    let ret: Vec<_> = file
      .info
      .document_symbols(&self.syms_tys, path)
      .into_iter()
      .filter_map(|s| symbol(&file.syntax, s))
      .collect();
    Some(ret)
  }

  /// Returns all references to the position.
  #[must_use]
  pub fn find_all_references(
    &self,
    pos: WithPath<PositionUtf16>,
  ) -> Option<Vec<WithPath<RangeUtf16>>> {
    let ft = source_files::file_and_token(&self.source_files, pos)?;
    let (_, indices) = ft.get_ptr_and_indices()?;
    let ret = indices.iter().flat_map(|&idx| {
      let def = def::Def::Path(def::Path::Regular(pos.path), idx);
      self.source_files.iter().flat_map(move |(&path, sf)| {
        sf.info.get_with_def(def).filter_map(move |idx| {
          let ptr = sf.syntax.lower.ptrs.hir_to_ast(idx)?;
          Some(path.wrap(sf.syntax.pos_db.range_utf16(ptr.text_range())?))
        })
      })
    });
    Some(ret.collect())
  }

  /// Returns all completions for the position.
  #[must_use]
  pub fn completions(&self, pos: WithPath<PositionUtf16>) -> Option<Vec<CompletionItem>> {
    let ft = source_files::file_and_token(&self.source_files, pos)?;
    match ft.token.kind() {
      SyntaxKind::Name | SyntaxKind::Dot => {}
      _ => return None,
    }
    let grandparent = ft.token.parent()?.parent()?;
    let path = sml_syntax::ast::Path::cast(grandparent)?;
    let kind = completion_kind(&path);
    let mut prefix = Vec::<sml_syntax::kind::SyntaxToken>::new();
    for part in path.name_star_eq_dots() {
      let Some(name_tok) = part.name_star_eq() else { break };
      if name_tok.token == ft.token {
        break;
      }
      let Some(dot) = part.dot() else { break };
      prefix.push(name_tok.token);
      if dot == ft.token {
        break;
      }
    }
    let envs: Vec<&Env> = match ft.get_scope() {
      Some(scope) => {
        ft.file.info.scope_envs(scope).chain(std::iter::once(&ft.file.scope.env)).collect()
      }
      None => vec![&ft.file.info.basis().env, &ft.file.scope.env],
    };
    let mut ret = Vec::<CompletionItem>::new();
    let mut seen = SeenNames::default();
    if let Some((first, rest)) = prefix.split_first() {
      let mut env = envs.into_iter().find_map(|env| env.str_env.get(first.text()))?;
      for name in rest {
        env = env.str_env.get(name.text())?;
      }
      self.env_completions(env, kind, &mut seen, &mut ret);
    } else {
      for env in envs {
        self.env_completions(env, kind, &mut seen, &mut ret);
      }
    }
    Some(ret)
  }

  fn env_completions<'a>(
    &self,
    env: &'a Env,
    kind: CompletionKind,
    seen: &mut SeenNames<'a>,
    ac: &mut Vec<CompletionItem>,
  ) {
    for (name, env) in env.str_env.iter() {
      if name.as_str().starts_with('\'') || !seen.str.insert(name) {
        continue;
      }
      ac.push(CompletionItem {
        label: name.as_str().to_owned(),
        kind: sml_namespace::SymbolKind::Structure,
        detail: None,
        documentation: self.get_defs_doc(&env.defs),
      });
    }
    match kind {
      CompletionKind::Val => {
        for (name, val_info) in env.val_env.iter() {
          if name.as_str().starts_with('\'') || !seen.val.insert(name) {
            continue;
          }
          let ty_scheme = val_info.ty_scheme.display(&self.syms_tys, config::DiagnosticLines::Many);
          ac.push(CompletionItem {
            label: name.as_str().to_owned(),
            kind: sml_symbol_kind::get(&self.syms_tys.tys, val_info),
            detail: Some(ty_scheme.to_string()),
            documentation: self.get_defs_doc(&val_info.defs),
          });
        }
      }
      CompletionKind::Ty => {
        for (name, ty_info) in env.ty_env.iter() {
          if name.as_str().starts_with('\'') || !seen.ty.insert(name) {
            continue;
          }
          let ty_scheme = ty_info.ty_scheme.display(&self.syms_tys, config::DiagnosticLines::Many);
          ac.push(CompletionItem {
            label: name.as_str().to_owned(),
            kind: sml_namespace::SymbolKind::Type,
            detail: Some(ty_scheme.to_string()),
            documentation: self.get_defs_doc(&ty_info.defs),
          });
        }
      }
      CompletionKind::Str => {}
    }
  }

  fn get_defs_doc(&self, defs: &def::Set) -> Option<String> {
    defs.iter().filter_map(|&x| self.get_doc(x)).fold(None, |ac, x| match ac {
      None => Some(x.to_owned()),
      Some(mut ac) => {
        ac.push_str("\n\n---\n\n");
        ac.push_str(x);
        Some(ac)
      }
    })
  }

  /// Returns all inlay hints for the range.
  #[must_use]
  pub fn inlay_hints(&self, range: WithPath<RangeUtf16>) -> Option<Vec<InlayHint>> {
    let file = self.source_files.get(&range.path)?;
    let arenas = &file.syntax.lower.arenas;
    let mut hints = Vec::<InlayHint>::new();
    let val_binds = arenas
      .dec
      .iter()
      .filter_map(|(_, dec)| match dec {
        sml_hir::Dec::Val(_, val_binds, sml_hir::ValFlavor::Val) => Some(val_binds),
        _ => None,
      })
      .flatten();
    for val_bind in val_binds {
      inlay_hint_pat(&mut hints, &self.syms_tys, file, val_bind.pat, false);
    }
    let param_pats = {
      // need to do two iters here because the FunCase tuple case yields many pats, but the Fn and
      // FunCase non-tuple case yield only one.
      let fun_case_tuple_pats = arenas
        .exp
        .iter()
        .filter_map(|(_, exp)| match exp {
          sml_hir::Exp::Fn(cs, sml_hir::FnFlavor::FunCase { tuple: true }) => {
            match &arenas.pat[cs.first()?.pat?] {
              sml_hir::Pat::Record { rows, .. } => Some(rows.iter().map(|&(_, pat)| pat)),
              _ => unreachable!("non-Record pat for FunCase with tuple: true"),
            }
          }
          _ => None,
        })
        .flatten();
      let fn_and_fun_case_non_tuple_pats = arenas.exp.iter().map(|(_, exp)| match exp {
        sml_hir::Exp::Fn(
          cs,
          sml_hir::FnFlavor::Fn | sml_hir::FnFlavor::FunCase { tuple: false },
        ) => cs.first()?.pat,
        _ => None,
      });
      std::iter::empty().chain(fun_case_tuple_pats).chain(fn_and_fun_case_non_tuple_pats)
    };
    for pat in param_pats {
      inlay_hint_pat(&mut hints, &self.syms_tys, file, pat, true);
    }
    let fun_return_ty_hints = arenas
      .dec
      .iter()
      .filter_map(|(_, dec)| match dec {
        sml_hir::Dec::Val(_, val_binds, sml_hir::ValFlavor::Fun) => Some(val_binds),
        _ => None,
      })
      .flat_map(|xs| xs.iter().filter_map(|x| x.exp))
      .filter_map(|mut exp| {
        let func = loop {
          match &arenas.exp[exp] {
            sml_hir::Exp::Fn(arms, sml_hir::FnFlavor::FunArg) => exp = arms.first()?.exp?,
            sml_hir::Exp::App(func, _) => break (*func)?,
            _ => unreachable!("non-(FunArg Fn) or App exp for Fun Val"),
          }
        };
        let fst_arm_body = match &arenas.exp[func] {
          sml_hir::Exp::Fn(arms, sml_hir::FnFlavor::FunCase { .. }) => arms.first()?.exp?,
          _ => unreachable!("non-(FunCase Fn) for Fun Val App func"),
        };
        match &arenas.exp[fst_arm_body] {
          sml_hir::Exp::Typed(_, _, sml_hir::TypedFlavor::Fun) => None,
          _ => Some((exp, fst_arm_body)),
        }
      })
      .filter_map(|(ptr_exp, exp)| {
        let ptr = file.syntax.lower.ptrs.hir_to_ast(ptr_exp.into())?;
        let fun_bind_ptr = ptr.cast::<sml_syntax::ast::FunBind>()?;
        let fun_bind = fun_bind_ptr.to_node(file.syntax.parse.root.syntax());
        let case = fun_bind.fun_bind_cases().next()?;
        if case.ty_annotation().is_some() {
          return None;
        }
        let end = case.pats().last()?.syntax().text_range().end();
        let position = file.syntax.pos_db.position_utf16(end)?;
        let label = file.info.show_ty_annot(&self.syms_tys, exp)?;
        Some(InlayHint { position, label })
      });
    hints.extend(fun_return_ty_hints);
    Some(hints)
  }
}

fn inlay_hint_pat(
  ac: &mut Vec<InlayHint>,
  st: &sml_statics_types::St,
  file: &mlb_statics::SourceFile,
  pat: sml_hir::PatIdx,
  parens: bool,
) {
  let Some(pat) = pat else { return };
  match &file.syntax.lower.arenas.pat[pat] {
    // - the type of SCons should be quite clear.
    // - if a pattern is explicitly typed, don't show any inlay hint types in that pattern at all.
    sml_hir::Pat::SCon(_) | sml_hir::Pat::Typed(_, _) => {}
    // stop on wildcards, constructors (i.e. both variables and "actual" constructors), and vectors
    // (which are like lists, which are handled by the constructor case).
    sml_hir::Pat::Wild | sml_hir::Pat::Con(_, _) | sml_hir::Pat::Vector(_) => {
      let Some(mut ty_annot) = file.info.show_pat_ty_annot(st, pat) else { return };
      let Some(ptr) = file.syntax.lower.ptrs.hir_to_ast(pat.into()) else { return };
      let Some(range) = file.syntax.pos_db.range_utf16(ptr.text_range()) else { return };
      if parens {
        ac.push(InlayHint { position: range.start, label: "(".to_owned() });
        ty_annot.push(')');
      }
      ac.push(InlayHint { position: range.end, label: ty_annot });
    }
    // recursive cases.
    sml_hir::Pat::Record { rows, .. } => {
      for &(_, pat) in rows {
        inlay_hint_pat(ac, st, file, pat, false);
      }
    }
    sml_hir::Pat::As(_, pat) => inlay_hint_pat(ac, st, file, *pat, parens),
    sml_hir::Pat::Or(or_pat) => {
      for pat in or_pat.all_pats() {
        inlay_hint_pat(ac, st, file, pat, true);
      }
    }
  }
}

/// An error when formatting a file.
#[derive(Debug)]
pub enum FormatError {
  /// Formatting was disabled.
  Disabled,
  /// There was no file to format.
  NoFile,
  /// A naive formatting error.
  NaiveFmt(sml_naive_fmt::Error),
  /// A smlfmt error.
  Smlfmt(SmlfmtError),
}

/// An error when running [`smlfmt`][1] as an external process.
///
/// [1]: https://github.com/shwestrick/smlfmt
#[derive(Debug)]
pub enum SmlfmtError {
  /// Couldn't spawn the process.
  Spawn(std::io::Error),
  /// Couldn't write the contents of the file to the process.
  WriteAll(std::io::Error),
  /// Couldn't wait for the process to return the result back.
  Wait(std::io::Error),
  /// The process terminated unsuccessfully, and outputted stderr.
  Unsuccessful(Vec<u8>),
  /// There was a UTF-8 conversion error.
  Utf8(std::string::FromUtf8Error),
}

impl From<SmlfmtError> for FormatError {
  fn from(e: SmlfmtError) -> Self {
    Self::Smlfmt(e)
  }
}

impl fmt::Display for SmlfmtError {
  fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
    match self {
      SmlfmtError::Spawn(_) => f.write_str("couldn't spawn `smlfmt`")?,
      SmlfmtError::WriteAll(_) => f.write_str("couldn't write data to `smlfmt`")?,
      SmlfmtError::Wait(_) => f.write_str("couldn't read data from `smlfmt`")?,
      SmlfmtError::Unsuccessful(_) => f.write_str("`smlfmt` exited unsuccessfully")?,
      SmlfmtError::Utf8(_) => f.write_str("couldn't convert `smlfmt` output to UTF-8")?,
    }
    if f.alternate()
      && let Some(e) = self.source()
    {
      write!(f, ": {e}")?;
    }
    Ok(())
  }
}

impl Error for SmlfmtError {
  fn source(&self) -> Option<&(dyn Error + 'static)> {
    match self {
      SmlfmtError::Spawn(e) | SmlfmtError::WriteAll(e) | SmlfmtError::Wait(e) => Some(e),
      SmlfmtError::Utf8(e) => Some(e),
      SmlfmtError::Unsuccessful(_) => None,
    }
  }
}

/// A symbol.
#[derive(Debug)]
pub struct DocumentSymbol {
  /// The name of the symbol.
  pub name: String,
  /// What kind of symbol this is.
  pub kind: sml_namespace::SymbolKind,
  /// Detail about this symbol.
  pub detail: Option<String>,
  /// The range of the whole symbol.
  pub range: text_pos::RangeUtf16,
  /// The range of just the name.
  pub selection_range: text_pos::RangeUtf16,
  /// Children of this symbol.
  pub children: Vec<DocumentSymbol>,
}

fn symbol(
  file: &sml_file_syntax::SourceFileSyntax,
  sym: sml_statics::info::DocumentSymbol,
) -> Option<DocumentSymbol> {
  let text_range = file.lower.ptrs.hir_to_ast(sym.idx)?.text_range();
  let range = file.pos_db.range_utf16(text_range)?;
  Some(DocumentSymbol {
    name: sym.name,
    kind: sym.kind,
    detail: sym.detail,
    range,
    // TODO improve
    selection_range: range,
    children: sym.children.into_iter().filter_map(|s| symbol(file, s)).collect(),
  })
}

/// An inlay hint. The kind is always "type".
#[derive(Debug)]
pub struct InlayHint {
  /// The position.
  pub position: text_pos::PositionUtf16,
  /// The label.
  pub label: String,
}

/// A completion item.
#[derive(Debug)]
pub struct CompletionItem {
  /// The label.
  pub label: String,
  /// The kind.
  pub kind: sml_namespace::SymbolKind,
  /// Detail about it.
  pub detail: Option<String>,
  /// Markdown documentation for it.
  pub documentation: Option<String>,
}

#[derive(Debug, Clone, Copy)]
enum CompletionKind {
  Val,
  Ty,
  Str,
}

#[derive(Default)]
struct SeenNames<'a> {
  str: FxHashSet<&'a str_util::Name>,
  ty: FxHashSet<&'a str_util::Name>,
  val: FxHashSet<&'a str_util::Name>,
}

fn completion_kind(path: &sml_syntax::ast::Path) -> CompletionKind {
  let Some(parent) = path.syntax().parent() else {
    return CompletionKind::Val;
  };
  match parent.kind() {
    SyntaxKind::ConTy
    | SyntaxKind::OneArgConTy
    | SyntaxKind::DatCopyDec
    | SyntaxKind::WhereTypeSigExp => CompletionKind::Ty,
    SyntaxKind::OpenDec | SyntaxKind::PathStrExp | SyntaxKind::WhereSigExp => CompletionKind::Str,
    SyntaxKind::PathEq => {
      if parent.parent().and_then(ast::SharingTail::cast).is_some_and(|st| st.type_kw().is_some()) {
        CompletionKind::Ty
      } else {
        CompletionKind::Str
      }
    }
    _ => CompletionKind::Val,
  }
}
