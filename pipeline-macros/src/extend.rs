//! Pipeline extension: `extensible` (export a base's description) and
//! `extends` / `disable` (build a new pipeline from it).
//!
//! A proc macro sees only its own tokens, so an extensible base emits a hidden
//! `macro_rules!` holding its stage headers. `extends` invokes that macro, which
//! hands the headers plus the derived module to `__pipeline_extend`. Types cross
//! over as aliases in the base's `__slots` module, never as source text, so they
//! need not be nameable where the derived pipeline is written.

use std::collections::{HashMap, HashSet};

use proc_macro2::{Span, TokenStream as TokenStream2};
use quote::{ToTokens, format_ident, quote};
use syn::parse::{Parse, ParseStream};
use syn::visit::{self, Visit};
use syn::visit_mut::{self, VisitMut};
use syn::{
    Attribute, FnArg, GenericArgument, GenericParam, Ident, ItemFn, ItemMod, Lifetime, LitStr,
    PatType, Path, PathArguments, ReturnType, Token, Type, braced, parse_quote,
};

use crate::{
    PipelineArgs, has_prev_attr, has_skip_clear_attr, has_state_attr, has_unused_attr,
    is_controlflow_type, is_result_of_controlflow, is_result_type, is_stage_attr,
    normalized_target_ident,
};

/// Who may extend a pipeline.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Extensible {
    No,
    Crate,
    Public,
}

/// `extends = "path::to::base<Args>"`.
pub(crate) struct Extends {
    pub(crate) path: Path,
    generic_args: Vec<GenericArgument>,
    span: Span,
}

impl Extends {
    pub(crate) fn parse_lit(lit: &LitStr) -> syn::Result<Self> {
        let mut path: Path = lit.parse()?;
        let last = path
            .segments
            .last_mut()
            .ok_or_else(|| syn::Error::new(lit.span(), "`extends` must name a pipeline module"))?;
        let generic_args = match std::mem::take(&mut last.arguments) {
            PathArguments::None => Vec::new(),
            PathArguments::AngleBracketed(a) => a.args.into_iter().collect(),
            PathArguments::Parenthesized(_) => {
                return Err(syn::Error::new(
                    lit.span(),
                    "`extends` takes generic arguments in angle brackets, e.g. \"crate::base<T>\"",
                ));
            }
        };
        if path.segments.iter().any(|s| !s.arguments.is_none()) {
            return Err(syn::Error::new(
                lit.span(),
                "`extends`: only the last path segment may have generic arguments",
            ));
        }
        Ok(Extends {
            path,
            generic_args,
            span: lit.span(),
        })
    }
}

// ---------------------------------------------------------------------------
// Base side: `extensible`
// ---------------------------------------------------------------------------

pub(crate) struct BaseSpec<'a> {
    pub(crate) name: &'a Ident,
    pub(crate) generics: Option<&'a syn::Generics>,
    pub(crate) args: &'a [Ident],
    pub(crate) context: &'a [(Ident, Type)],
    pub(crate) external: &'a [Ident],
    pub(crate) fields: &'a [(Ident, Type)],
    pub(crate) error_ty: &'a Type,
    pub(crate) break_ty: Option<&'a Type>,
    pub(crate) reset_on_break: bool,
    pub(crate) stages: &'a [ItemFn],
    /// Paths of the stages this pipeline itself inherited.
    pub(crate) inherited: &'a HashMap<String, TokenStream2>,
}

/// Add the hidden `__slots` module to `module` and return the hidden macro.
pub(crate) fn export_base(
    module: &mut ItemMod,
    spec: &BaseSpec<'_>,
    scope: Extensible,
) -> TokenStream2 {
    let public = scope == Extensible::Public;
    let vis = if public {
        quote! { pub }
    } else {
        quote! { pub(crate) }
    };

    let mut aliases = Vec::new();
    let mut refs: HashMap<String, TokenStream2> = HashMap::new();
    let mut add_alias = |alias: Ident, ty: &Type| -> TokenStream2 {
        let (def, reference) = make_alias(&alias, ty, spec.generics);
        aliases.push(def);
        reference
    };
    for (name, ty) in spec.fields {
        let r = add_alias(format_ident!("__slot_{}", name), ty);
        refs.insert(name.to_string(), r);
    }
    for (name, ty) in spec.context {
        let Type::Reference(ty) = ty else {
            unreachable!("context types are inferred as references")
        };
        let r = add_alias(format_ident!("__slot_{}", name), &ty.elem);
        refs.insert(name.to_string(), r);
    }
    let error_ref = add_alias(format_ident!("__Error"), spec.error_ty);
    let break_ref = spec
        .break_ty
        .map(|ty| add_alias(format_ident!("__Break"), ty));

    let mut reexports = Vec::new();
    let mut stages = Vec::new();
    for stage in spec.stages {
        let name = &stage.sig.ident;
        let path = match spec.inherited.get(&name.to_string()) {
            None => quote! { #name },
            Some(origin) => {
                let mut origin: Path = parse_quote!(#origin);
                Reroot.visit_path_mut(&mut origin);
                let alias = format_ident!("__stage_{}", name);
                reexports.push(quote! { #vis use #origin as #alias; });
                quote! { __slots::#alias }
            }
        };
        let header = stage_header(stage, &refs);
        stages.push(quote! { { #path } #header });
    }

    if let Some((_, items)) = &mut module.content {
        // `super::super` is the scope the pipeline struct is emitted in, where
        // every field, context and error type is already required to resolve.
        items.push(parse_quote! {
            #[doc(hidden)]
            #[allow(
                non_camel_case_types, type_alias_bounds, private_interfaces, private_bounds,
                unused_imports, dead_code, missing_docs, unreachable_pub
            )]
            pub mod __slots {
                use super::super::*;
                #(#aliases)*
                #(#reexports)*
            }
        });
    }

    let BaseSpec {
        name,
        args,
        external,
        reset_on_break,
        ..
    } = spec;
    let context = spec.context.iter().map(|(n, _)| n);
    let generic_names = spec
        .generics
        .iter()
        .flat_map(|g| g.params.iter())
        .map(param_name);
    let macro_name = format_ident!("__pipeline_{}", name);
    let mod_ident = &module.ident;
    let export_attr = public.then(|| quote! { #[macro_export] });
    quote! {
        #[doc(hidden)]
        #[allow(unused_macros)]
        #export_attr
        macro_rules! #macro_name {
            ($callback:path, $($rest:tt)*) => {
                $callback! {
                    {
                        name { #name }
                        generics { #(#generic_names),* }
                        args { #(#args),* }
                        context { #(#context),* }
                        external { #(#external),* }
                        error { #error_ref }
                        controlflow_break { #break_ref }
                        reset_on_break { #reset_on_break }
                        stages { #(#stages)* }
                    }
                    $($rest)*
                }
            };
        }
        #[doc(hidden)]
        #[allow(unused_imports)]
        #vis use #macro_name as #mod_ident;
    }
}

/// A stage's signature with its types replaced by slot aliases and an empty body.
fn stage_header(stage: &ItemFn, refs: &HashMap<String, TokenStream2>) -> TokenStream2 {
    let name = &stage.sig.ident;
    let stage_attrs = stage.attrs.iter().filter(|a| is_stage_attr(a));
    let params = stage.sig.inputs.iter().filter_map(|input| {
        let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input else {
            return None;
        };
        let syn::Pat::Ident(pat_ident) = &**pat else {
            return None;
        };
        // The normalized name already accounts for `#[rename]` and `_` prefixes.
        let target = normalized_target_ident(attrs, &pat_ident.ident);
        let attrs = attrs.iter().filter(|a| is_param_modifier(a));
        let alias = &refs[&target.to_string()];
        let reference = match &**ty {
            Type::Reference(r) => {
                let mutability = &r.mutability;
                quote! { & #mutability }
            }
            _ => quote! {},
        };
        Some(quote! { #(#attrs)* #target: #reference #alias })
    });
    // Only the shape of the return type matters to the generated call.
    let ret = match &stage.sig.output {
        ReturnType::Type(_, ty) if is_result_of_controlflow(ty) => {
            quote! { -> Result<ControlFlow<()>, ()> }
        }
        ReturnType::Type(_, ty) if is_controlflow_type(ty) => quote! { -> ControlFlow<()> },
        ReturnType::Type(_, ty) if is_result_type(ty) => quote! { -> Result<(), ()> },
        _ => quote! {},
    };
    quote! { #(#stage_attrs)* fn #name(#(#params),*) #ret {} }
}

fn is_param_modifier(attr: &Attribute) -> bool {
    let one = std::slice::from_ref(attr);
    has_prev_attr(one) || has_skip_clear_attr(one) || has_state_attr(one) || has_unused_attr(one)
}

fn param_name(p: &GenericParam) -> TokenStream2 {
    match p {
        GenericParam::Lifetime(l) => l.lifetime.to_token_stream(),
        GenericParam::Type(t) => t.ident.to_token_stream(),
        GenericParam::Const(c) => c.ident.to_token_stream(),
    }
}

/// Build `pub type alias<..> = ty;` and the matching `alias<..>` reference.
///
/// The alias declares only the parameters `ty` mentions (an unused one is
/// E0091), plus one lifetime for each elided lifetime (an alias cannot elide).
fn make_alias(
    alias: &Ident,
    ty: &Type,
    generics: Option<&syn::Generics>,
) -> (TokenStream2, TokenStream2) {
    let mut ty = ty.clone();
    while let Type::Paren(syn::TypeParen { elem, .. }) | Type::Group(syn::TypeGroup { elem, .. }) =
        ty
    {
        ty = *elem;
    }
    let mut elided = NameElided::default();
    elided.visit_type_mut(&mut ty);
    // Behind a reference `dyn Trait` borrows; in an alias it would be `'static`.
    if let Type::TraitObject(obj) = &mut ty
        && !obj
            .bounds
            .iter()
            .any(|b| matches!(b, syn::TypeParamBound::Lifetime(_)))
    {
        let lt = elided.fresh();
        obj.bounds.push(syn::TypeParamBound::Lifetime(lt));
    }

    let all: Vec<&GenericParam> = generics.iter().flat_map(|g| g.params.iter()).collect();
    let all_names: HashSet<String> = all.iter().map(|p| param_name(p).to_string()).collect();
    let mut usage = ParamUsage::new(&all_names);
    usage.visit_type(&ty);
    Reroot.visit_type_mut(&mut ty);

    let within_used = |visit: &dyn Fn(&mut ParamUsage<'_>)| {
        let mut u = ParamUsage::new(&all_names);
        visit(&mut u);
        u.used.is_subset(&usage.used)
    };

    let used: Vec<&GenericParam> = all
        .into_iter()
        .filter(|p| usage.used.contains(&param_name(p).to_string()))
        .collect();
    let decls = used.iter().map(|p| match p {
        GenericParam::Lifetime(l) => l.lifetime.to_token_stream(),
        GenericParam::Const(c) => {
            let (ident, ty) = (&c.ident, &c.ty);
            quote! { const #ident: #ty }
        }
        GenericParam::Type(t) => {
            let ident = &t.ident;
            // Bounds on an alias only serve to resolve `T::Assoc`.
            let bounds = t
                .bounds
                .iter()
                .filter(|b| usage.assoc_shorthand && within_used(&|u| u.visit_type_param_bound(b)))
                .map(|b| {
                    let mut b = b.clone();
                    Reroot.visit_type_param_bound_mut(&mut b);
                    b
                });
            quote! { #ident: #(#bounds)+* }
        }
    });
    let predicates: Vec<_> = generics
        .and_then(|g| g.where_clause.as_ref())
        .into_iter()
        .flat_map(|w| w.predicates.iter())
        .filter(|p| usage.assoc_shorthand && within_used(&|u| u.visit_where_predicate(p)))
        .map(|p| {
            let mut p = p.clone();
            Reroot.visit_where_predicate_mut(&mut p);
            p
        })
        .collect();
    let where_clause = (!predicates.is_empty()).then(|| quote! { where #(#predicates),* });

    let elided_decls = &elided.names;
    let elided_args = elided.names.iter().map(|_| quote! { '_ });
    let used_args = used.iter().map(|p| param_name(p));

    let def = quote! { pub type #alias<#(#elided_decls,)* #(#decls),*> #where_clause = #ty; };
    let reference = quote! { __slots::#alias<#(#elided_args,)* #(#used_args),*> };
    (def, reference)
}

/// Which pipeline generic parameters a type mentions.
struct ParamUsage<'a> {
    names: &'a HashSet<String>,
    used: HashSet<String>,
    /// Saw `T::Assoc`, which needs `T`'s bounds to resolve.
    assoc_shorthand: bool,
}

impl<'a> ParamUsage<'a> {
    fn new(names: &'a HashSet<String>) -> Self {
        ParamUsage {
            names,
            used: HashSet::new(),
            assoc_shorthand: false,
        }
    }
}

impl<'ast> Visit<'ast> for ParamUsage<'_> {
    fn visit_path(&mut self, path: &'ast Path) {
        if path.leading_colon.is_none()
            && let Some(first) = path.segments.first()
        {
            let name = first.ident.to_string();
            if self.names.contains(&name) {
                self.used.insert(name);
                self.assoc_shorthand |= path.segments.len() > 1;
            }
        }
        visit::visit_path(self, path);
    }
    fn visit_lifetime(&mut self, lt: &'ast Lifetime) {
        let name = lt.to_token_stream().to_string();
        if self.names.contains(&name) {
            self.used.insert(name);
        }
    }
}

/// Gives every elided lifetime (`'_` or `&T`) a name.
#[derive(Default)]
struct NameElided {
    names: Vec<Lifetime>,
}

impl NameElided {
    fn fresh(&mut self) -> Lifetime {
        let lt = Lifetime::new(&format!("'__e{}", self.names.len()), Span::call_site());
        self.names.push(lt.clone());
        lt
    }
}

impl VisitMut for NameElided {
    fn visit_lifetime_mut(&mut self, lt: &mut Lifetime) {
        if lt.ident == "_" {
            *lt = self.fresh();
        }
    }
    fn visit_type_reference_mut(&mut self, r: &mut syn::TypeReference) {
        if r.lifetime.is_none() {
            r.lifetime = Some(self.fresh());
        }
        visit_mut::visit_type_reference_mut(self, r);
    }
    // Elision inside `fn(&T)` / `Fn(&T)` is higher-ranked and stays legal.
    fn visit_type_bare_fn_mut(&mut self, _: &mut syn::TypeBareFn) {}
    fn visit_parenthesized_generic_arguments_mut(
        &mut self,
        _: &mut syn::ParenthesizedGenericArguments,
    ) {
    }
}

/// Rewrites `self::` / `super::` paths for use two modules further down.
struct Reroot;

impl Reroot {
    fn extra_segments(path: &Path) -> usize {
        match path.segments.first() {
            Some(s) if path.leading_colon.is_none() && s.ident == "self" => 1,
            Some(s) if path.leading_colon.is_none() && s.ident == "super" => 2,
            _ => 0,
        }
    }
}

impl VisitMut for Reroot {
    fn visit_path_mut(&mut self, path: &mut Path) {
        let extra = Self::extra_segments(path);
        if extra > 0 {
            let skip = if extra == 1 { 1 } else { 0 };
            let rest: Vec<_> = path.segments.iter().skip(skip).cloned().collect();
            *path = parse_quote! { super::super #(::#rest)* };
        }
        visit_mut::visit_path_mut(self, path);
    }
    fn visit_type_path_mut(&mut self, tp: &mut syn::TypePath) {
        let extra = Self::extra_segments(&tp.path);
        if let Some(q) = &mut tp.qself
            && q.position > 0
        {
            q.position += extra;
        }
        visit_mut::visit_type_path_mut(self, tp);
    }
}

// ---------------------------------------------------------------------------
// Derived side: `extends`
// ---------------------------------------------------------------------------

/// Input of `__pipeline_extend!`: the base's description, the derived
/// pipeline's attribute arguments, and the derived module.
pub(crate) struct ExtendInput {
    base: BaseDescription,
    pub(crate) attr: PipelineArgs,
    pub(crate) module: ItemMod,
}

struct BaseDescription {
    name: Ident,
    generics: Vec<TokenStream2>,
    args: Vec<Ident>,
    context: Vec<Ident>,
    external: Vec<Ident>,
    error: Type,
    break_ty: Option<Type>,
    reset_on_break: bool,
    stages: Vec<(TokenStream2, ItemFn)>,
}

impl Parse for ExtendInput {
    fn parse(input: ParseStream) -> syn::Result<Self> {
        let content;
        braced!(content in input);
        let base = content.parse()?;
        let content;
        braced!(content in input);
        let attr = content.parse()?;
        let module = input.parse()?;
        Ok(ExtendInput { base, attr, module })
    }
}

impl Parse for BaseDescription {
    fn parse(input: ParseStream) -> syn::Result<Self> {
        fn section<T>(
            input: ParseStream,
            key: &str,
            parse: impl FnOnce(ParseStream) -> syn::Result<T>,
        ) -> syn::Result<T> {
            let found: Ident = input.parse()?;
            if found != key {
                return Err(syn::Error::new(
                    found.span(),
                    format!(
                        "malformed base pipeline description: expected `{key}`, found `{found}` \
                         (do the two crates use the same pipeline-dsl version?)"
                    ),
                ));
            }
            let content;
            braced!(content in input);
            parse(&content)
        }
        fn idents(input: ParseStream) -> syn::Result<Vec<Ident>> {
            Ok(input
                .parse_terminated(Ident::parse, Token![,])?
                .into_iter()
                .collect())
        }

        Ok(BaseDescription {
            name: section(input, "name", |i| i.parse())?,
            generics: section(input, "generics", |i| {
                let args = i.parse_terminated(GenericArgument::parse, Token![,])?;
                Ok(args.iter().map(|a| a.to_token_stream()).collect())
            })?,
            args: section(input, "args", idents)?,
            context: section(input, "context", idents)?,
            external: section(input, "external", idents)?,
            error: section(input, "error", |i| i.parse())?,
            break_ty: section(input, "controlflow_break", |i| {
                if i.is_empty() {
                    Ok(None)
                } else {
                    i.parse().map(Some)
                }
            })?,
            reset_on_break: section(input, "reset_on_break", |i| {
                Ok(i.parse::<syn::LitBool>()?.value)
            })?,
            stages: section(input, "stages", |i| {
                let mut stages = Vec::new();
                while !i.is_empty() {
                    let path;
                    braced!(path in i);
                    stages.push((path.parse::<TokenStream2>()?, i.parse::<ItemFn>()?));
                }
                Ok(stages)
            })?,
        })
    }
}

/// What a derived pipeline takes from its base. Empty for an ordinary pipeline.
#[derive(Default)]
pub(crate) struct Inherited {
    pub(crate) stages: Vec<ItemFn>,
    /// Stage name -> path to call it by.
    pub(crate) paths: HashMap<String, TokenStream2>,
    /// Slot -> the disabled base stage that wrote it.
    pub(crate) disabled_writers: HashMap<String, Ident>,
}

/// Resolve the base against the derived pipeline: drop disabled stages, bind
/// generics, and merge the base's inputs into `input.attr`.
pub(crate) fn inherit(input: &mut ExtendInput, local: &[ItemFn]) -> syn::Result<Inherited> {
    let ExtendInput { base, attr, .. } = input;
    let extends = attr
        .extends
        .as_ref()
        .ok_or_else(|| syn::Error::new(Span::call_site(), "missing `extends`"))?;
    // Keep call-site name resolution, but point diagnostics at the `extends` string.
    let span = Span::call_site().located_at(extends.span);

    if base.generics.len() != extends.generic_args.len() {
        let names: Vec<String> = base
            .generics
            .iter()
            .map(|g| g.to_string().replace(' ', ""))
            .collect();
        let hint = if names.is_empty() {
            "it has no generic parameters".to_string()
        } else {
            format!("its generic parameters are <{}>", names.join(", "))
        };
        return Err(syn::Error::new(
            extends.span,
            format!(
                "base pipeline '{}' expects {} generic argument(s) but `extends` gives {}; {hint}",
                base.name,
                names.len(),
                extends.generic_args.len(),
            ),
        ));
    }
    let mut bind = BindBase {
        module: &extends.path,
        generics: base
            .generics
            .iter()
            .map(|g| g.to_string())
            .zip(extends.generic_args.iter().cloned())
            .collect(),
    };

    for name in &attr.disable {
        if !base.stages.iter().any(|(_, s)| s.sig.ident == *name) {
            let known: Vec<String> = base
                .stages
                .iter()
                .map(|(_, s)| s.sig.ident.to_string())
                .collect();
            return Err(syn::Error::new(
                name.span(),
                format!(
                    "cannot disable '{name}': base pipeline '{}' has no such stage (stages: {})",
                    base.name,
                    known.join(", ")
                ),
            ));
        }
    }

    let mut out = Inherited::default();
    for (path, mut stage) in std::mem::take(&mut base.stages) {
        let name = stage.sig.ident.clone();
        if attr.disable.contains(&name) {
            for (target, param) in params(&stage) {
                if matches!(&*param.ty, Type::Reference(r) if r.mutability.is_some())
                    && !has_state_attr(&param.attrs)
                {
                    out.disabled_writers
                        .insert(target.to_string(), name.clone());
                }
            }
            continue;
        }
        if let Some(dup) = local.iter().find(|s| s.sig.ident == name) {
            return Err(syn::Error::new(
                dup.sig.ident.span(),
                format!(
                    "stage '{name}' already exists in base pipeline '{}'; add it to `disable` to \
                     replace it, or use a different name",
                    base.name
                ),
            ));
        }
        bind.visit_item_fn_mut(&mut stage);
        let module = bind.module;
        out.paths
            .insert(name.to_string(), quote! { #module::#path });
        out.stages.push(respan(stage, span)?);
    }

    // Inputs no active stage uses are dropped; a role the derived pipeline
    // declares itself replaces the inherited one.
    let used: HashSet<String> = out
        .stages
        .iter()
        .chain(local)
        .flat_map(|s| params(s).map(|(target, _)| target.to_string()))
        .collect();
    let declared: HashSet<String> = [&attr.args, &attr.context_names, &attr.external_names]
        .into_iter()
        .flatten()
        .map(|i| i.to_string())
        .collect();
    let merge = |inherited: &[Ident], own: &mut Vec<Ident>| {
        let mut merged: Vec<Ident> = inherited
            .iter()
            .map(|i| format_ident!("{}", i.to_string()))
            .filter(|i| used.contains(&i.to_string()) && !declared.contains(&i.to_string()))
            .collect();
        merged.append(own);
        *own = merged;
    };
    merge(&base.args, &mut attr.args);
    merge(&base.context, &mut attr.context_names);
    merge(&base.external, &mut attr.external_names);

    if attr.error_ty.is_none() {
        bind.visit_type_mut(&mut base.error);
        attr.error_ty = Some(respan(&base.error, span)?);
    }
    if attr.break_ty.is_none()
        && let Some(ty) = &mut base.break_ty
    {
        bind.visit_type_mut(ty);
        attr.break_ty = Some(respan(&*ty, span)?);
    }
    attr.reset_on_break.get_or_insert(base.reset_on_break);
    Ok(out)
}

fn params(stage: &ItemFn) -> impl Iterator<Item = (Ident, &PatType)> {
    stage.sig.inputs.iter().filter_map(|input| {
        if let FnArg::Typed(param) = input
            && let syn::Pat::Ident(pat) = &*param.pat
        {
            return Some((normalized_target_ident(&param.attrs, &pat.ident), param));
        }
        None
    })
}

/// Qualifies `__slots::alias<..>` with the base path and substitutes the
/// `extends` arguments for the base's generic parameters.
struct BindBase<'a> {
    module: &'a Path,
    generics: HashMap<String, GenericArgument>,
}

impl VisitMut for BindBase<'_> {
    fn visit_path_mut(&mut self, path: &mut Path) {
        if path.segments.first().is_none_or(|s| s.ident != "__slots") {
            return visit_mut::visit_path_mut(self, path);
        }
        if let Some(last) = path.segments.last_mut()
            && let PathArguments::AngleBracketed(args) = &mut last.arguments
        {
            for arg in &mut args.args {
                if let Some(bound) = self.generics.get(&arg.to_token_stream().to_string()) {
                    *arg = bound.clone();
                }
            }
        }
        let mut full = self.module.clone();
        full.segments.extend(std::mem::take(&mut path.segments));
        *path = full;
    }
}

fn respan<T: ToTokens, U: Parse>(item: T, span: Span) -> syn::Result<U> {
    fn walk(tokens: TokenStream2, span: Span) -> TokenStream2 {
        tokens
            .into_iter()
            .map(|mut tt| {
                if let proc_macro2::TokenTree::Group(g) = &tt {
                    let mut g = proc_macro2::Group::new(g.delimiter(), walk(g.stream(), span));
                    g.set_span(span);
                    return proc_macro2::TokenTree::Group(g);
                }
                tt.set_span(span);
                tt
            })
            .collect()
    }
    syn::parse2(walk(item.to_token_stream(), span))
}
