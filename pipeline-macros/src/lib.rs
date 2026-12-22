extern crate proc_macro;
mod extend;

use extend::{BaseSpec, ExtendInput, Extends, Extensible, Inherited, export_base, inherit};
use proc_macro::TokenStream;
use proc_macro_crate::{FoundCrate, crate_name};
use proc_macro2::TokenStream as TokenStream2;
use quote::{format_ident, quote};

use syn::{
    Attribute, Expr, ExprLit, FnArg, Ident, ItemFn, ItemMod, Lit, LitStr, Meta, MetaNameValue,
    PatType, Type,
    parse::{Parse, ParseStream},
    parse_macro_input, parse_quote,
    spanned::Spanned,
};
#[proc_macro_attribute]
pub fn pipeline(attr: TokenStream, item: TokenStream) -> TokenStream {
    let attr_tokens = TokenStream2::from(attr.clone());
    let attr_args = parse_macro_input!(attr as PipelineArgs);
    let mut module = parse_macro_input!(item as ItemMod);

    // `extends`: the base's description is only available through its hidden
    // macro, so continue in `__pipeline_extend`.
    if let Some(extends) = &attr_args.extends {
        let base = &extends.path;
        let krate = main_crate_ident();
        let root = (krate != "crate").then(|| quote! { :: });
        return quote! {
            #base! { #root #krate::__pipeline_extend, { #attr_tokens } #module }
        }
        .into();
    }

    let stages = extract_stages(&mut module);
    expand_pipeline(attr_args, module, stages, Inherited::default())
        .unwrap_or_else(|e| e.to_compile_error())
        .into()
}

/// Second half of `#[pipeline(extends = "...")]`. Not public API.
#[doc(hidden)]
#[proc_macro]
pub fn __pipeline_extend(input: TokenStream) -> TokenStream {
    let mut input = parse_macro_input!(input as ExtendInput);
    let local = extract_stages(&mut input.module);
    inherit(&mut input, &local)
        .and_then(|mut inherited| {
            let mut stages = std::mem::take(&mut inherited.stages);
            stages.extend(local);
            expand_pipeline(input.attr, input.module, stages, inherited)
        })
        .unwrap_or_else(|e| e.to_compile_error())
        .into()
}

fn main_crate_ident() -> Ident {
    // Generated code references runtime support (`Reset`, the default `Error`)
    // through the `pipeline-dsl` front-end, which re-exports them. We resolve the
    // caller's name for that crate so a dependency rename works; `crate_name`
    // works correctly here because `pipeline-dsl`'s lib name equals its
    // normalized package name (no lib-name override, unlike `pipeline-core`).
    // Targeting the front-end (not `pipeline-core`) is what lets a `#[pipeline]`
    // user depend on `pipeline-dsl` alone.
    match crate_name("pipeline-dsl") {
        Ok(FoundCrate::Itself) => format_ident!("crate"),
        Ok(FoundCrate::Name(name)) => format_ident!("{}", name),
        Err(_) => format_ident!("pipeline_dsl"),
    }
}

/// Generate the pipeline for `stages`: the inherited ones first (their paths are
/// in `inherited`), then those defined in `module`.
fn expand_pipeline(
    attr_args: PipelineArgs,
    mut module: ItemMod,
    stages: Vec<ItemFn>,
    inherited: Inherited,
) -> syn::Result<TokenStream2> {
    let main_crate_ident = main_crate_ident();
    let mod_ident = module.ident.clone();

    let pipeline_name = attr_args.name;
    let pipeline_generics = attr_args.generics.as_ref();
    let pipeline_name_str = quote! {#pipeline_name}.to_string();
    let constructor_args = attr_args.args;
    let context_names = &attr_args.context_names;

    // Infer the context types from the stages.  Multiple context names are supported.
    let context_params: Vec<(Ident, Type)> = if !attr_args.context_names.is_empty() {
        infer_context_types(&stages, &attr_args.context_names, &inherited)?
    } else {
        Vec::new()
    };

    // Collect unique parameters from all stages, excluding any context parameters
    let (fields, field_names, pipeline_vars) = collect_fields(&stages, &attr_args.context_names);

    // Determine error type: user-specified or default to pipeline::Error
    let error_ty = attr_args
        .error_ty
        .clone()
        .unwrap_or_else(|| parse_quote!(#main_crate_ident::Error));

    // Perform Dependency Analysis and Topological Sort
    // Pass constructor_args into generate_compute_calls so it can detect missing inputs.
    let reset_on_break = attr_args.reset_on_break.unwrap_or(false);
    let (compute_calls, prev_slots) = generate_compute_calls(
        &stages,
        context_names,
        &mod_ident,
        &constructor_args,
        &attr_args.external_names,
        attr_args.break_ty.as_ref(),
        reset_on_break,
        attr_args.stats,
        &error_ty,
        &main_crate_ident,
        &inherited,
    )?;

    // Collect the fields whose per-cycle dirty state the pipeline must clear at the
    // end of each `compute()`. This is every stage-written field, plus every field
    // declared `external = "..."`: although no stage produces an external field, the
    // caller commits into it each cycle (setting dirty flags), so those flags must be
    // cleared alongside the stage outputs to keep dirty-tracking per-cycle.
    let mut output_vars = collect_outputs(&stages, context_names);
    for name in &attr_args.external_names {
        output_vars.insert(name.to_string());
    }

    // Generate the PUML Diagram Content
    let puml_content = generate_puml(&stages, context_names);

    // Build the diagram spec JSON, then bake it + its HTML rendering.
    let diagram_json = generate_diagram_json(&pipeline_name_str, &stages, context_names);
    let html_diagram = pipeline_diagram::render_html(&diagram_json)
        .expect("macro-generated diagram JSON is valid");

    // Fields that must be private (not `pub`): constructor `args` and `#[state]`.
    let mut private_fields: HashSet<String> =
        constructor_args.iter().map(|i| i.to_string()).collect();
    private_fields.extend(collect_state_names(&stages, context_names));

    // Stage names in registration (module) order — the init order for the
    // optional per-stage stats vec, matching the indices used in `compute()`.
    let stage_names: Vec<String> = stages.iter().map(|s| s.sig.ident.to_string()).collect();

    // Generate the struct (context is not included)
    let struct_def = generate_struct(
        &pipeline_name,
        pipeline_generics,
        &fields,
        &pipeline_vars,
        &private_fields,
        attr_args.stats,
        &main_crate_ident,
    );

    // Generate the impl block
    let impl_block = generate_impl(
        &pipeline_name,
        pipeline_generics,
        &constructor_args,
        &fields,
        &compute_calls,
        &field_names,
        &puml_content,
        &diagram_json,
        &html_diagram,
        &context_params,
        &output_vars,
        &prev_slots,
        &error_ty,
        attr_args.break_ty.as_ref(),
        &main_crate_ident,
        attr_args.constructor_manual,
        attr_args.stats,
        &stage_names,
    );

    let base_macro = (attr_args.extensible != Extensible::No).then(|| {
        let spec = BaseSpec {
            name: &pipeline_name,
            generics: pipeline_generics,
            args: &constructor_args,
            context: &context_params,
            external: &attr_args.external_names,
            fields: &fields,
            error_ty: &error_ty,
            break_ty: attr_args.break_ty.as_ref(),
            reset_on_break,
            stages: &stages,
            inherited: &inherited.paths,
        };
        export_base(&mut module, &spec, attr_args.extensible)
    });

    // Reconstruct the module with stages unmodified
    Ok(quote! {
        #module

        #struct_def

        #impl_block

        #base_macro
    })
}

/// Parsed arguments for the `#[pipeline]` attribute.  The `context_names` field
/// stores zero or more names for context parameters (e.g. `context = "db, metrics"`).
struct PipelineArgs {
    /// Name of the pipeline container type
    name: Ident,
    generics: Option<syn::Generics>,
    args: Vec<Ident>,
    context_names: Vec<Ident>,
    external_names: Vec<Ident>,
    error_ty: Option<Type>,
    break_ty: Option<Type>,
    reset_on_break: Option<bool>,
    constructor_manual: bool,
    /// Bare `stats` flag: generate per-stage stats fields + methods.
    stats: bool,
    extensible: Extensible,
    extends: Option<Extends>,
    /// Base stages to leave out; only valid with `extends`.
    disable: Vec<Ident>,
}

impl Parse for PipelineArgs {
    fn parse(input: ParseStream) -> syn::Result<Self> {
        let mut name = None;
        let mut generics: Option<syn::Generics> = None;
        let mut args = Vec::new();
        let mut context_names: Vec<Ident> = Vec::new();
        let mut external_names: Vec<Ident> = Vec::new();
        let mut error_ty = None;
        let mut break_ty: Option<Type> = None;
        let mut reset_on_break = None;
        let mut constructor_manual = false;
        let mut stats = false;
        let mut extensible = Extensible::No;
        let mut extends = None;
        let mut disable: Vec<Ident> = Vec::new();
        let mut disable_span = None;

        while !input.is_empty() {
            let key: Ident = input.parse()?;
            // `stats` and `extensible` are bare flags (no `= value`).
            if (key == "stats" || key == "extensible") && !input.peek(syn::Token![=]) {
                if key == "stats" {
                    stats = true;
                } else {
                    extensible = Extensible::Crate;
                }
                if input.peek(syn::Token![,]) {
                    input.parse::<syn::Token![,]>()?;
                }
                continue;
            }
            input.parse::<syn::Token![=]>()?;
            if key == "name" {
                let value: LitStr = input.parse()?;
                name = Some(format_ident!("{}", value.value()));
            } else if key == "generics" {
                let value: LitStr = input.parse()?;
                let raw = value.value();
                // Allow users to pass either "<T, const N: usize>" or "T, const N: usize".
                let normalized = if raw.trim().starts_with('<') {
                    raw
                } else {
                    format!("<{}>", raw)
                };
                let g = syn::parse_str::<syn::Generics>(&normalized)
                    .map_err(|e| syn::Error::new(value.span(), format!("invalid generics: {e}")))?;
                generics = Some(g);
            } else if key == "args" {
                let value: LitStr = input.parse()?;
                args = value
                    .value()
                    .split(',')
                    .map(|s| format_ident!("{}", s.trim()))
                    .collect();
            } else if key == "context" {
                let value: LitStr = input.parse()?;
                context_names = value
                    .value()
                    .split(',')
                    .map(|p| format_ident!("{}", p.trim()))
                    .collect();
            } else if key == "external" {
                let value: LitStr = input.parse()?;
                external_names = value
                    .value()
                    .split(',')
                    .map(|s| s.trim())
                    .filter(|s| !s.is_empty())
                    .map(|s| format_ident!("{}", s))
                    .collect();
            } else if key == "error" {
                let value: LitStr = input.parse()?;
                // Parse the error type from the provided string
                error_ty = Some(syn::parse_str::<Type>(&value.value())?);
            } else if key == "controlflow_break" {
                let value: LitStr = input.parse()?;
                break_ty = Some(syn::parse_str::<Type>(&value.value())?);
            } else if key == "reset_on_break" {
                let value: LitStr = input.parse()?;
                let v = value.value();
                reset_on_break = Some(match v.as_str() {
                    "true" | "True" | "TRUE" => true,
                    "false" | "False" | "FALSE" => false,
                    _ => {
                        return Err(syn::Error::new_spanned(
                            value,
                            "reset_on_break must be 'true' or 'false'",
                        ));
                    }
                });
            } else if key == "extensible" {
                let value: LitStr = input.parse()?;
                extensible = match value.value().as_str() {
                    "crate" => Extensible::Crate,
                    "pub" => Extensible::Public,
                    _ => {
                        return Err(syn::Error::new_spanned(
                            value,
                            "extensible must be 'crate' (same as the bare flag) or 'pub'",
                        ));
                    }
                };
            } else if key == "extends" {
                let value: LitStr = input.parse()?;
                extends = Some(Extends::parse_lit(&value)?);
            } else if key == "disable" {
                let value: LitStr = input.parse()?;
                disable = value
                    .value()
                    .split(',')
                    .map(str::trim)
                    .filter(|s| !s.is_empty())
                    .map(|s| Ident::new(s, value.span()))
                    .collect();
                disable_span = Some(value.span());
            } else if key == "constructor" {
                let value: LitStr = input.parse()?;
                match value.value().as_str() {
                    "manual" => constructor_manual = true,
                    "auto" => constructor_manual = false,
                    _ => {
                        return Err(syn::Error::new_spanned(
                            value,
                            "constructor must be 'auto' (default) or 'manual'",
                        ));
                    }
                }
            } else {
                return Err(syn::Error::new_spanned(
                    key,
                    "Expected 'name', 'generics', 'args', 'context', 'external', 'error', 'controlflow_break', 'reset_on_break', 'constructor', 'extensible', 'extends', 'disable', or 'stats' in pipeline attribute",
                ));
            }
            if input.peek(syn::Token![,]) {
                input.parse::<syn::Token![,]>()?;
            }
        }

        let name = name.ok_or_else(|| {
            syn::Error::new(
                proc_macro2::Span::call_site(),
                "Missing 'name' in pipeline attribute",
            )
        })?;

        if let Some(span) = disable_span
            && extends.is_none()
        {
            return Err(syn::Error::new(
                span,
                "`disable` names stages of a base pipeline; it requires `extends`",
            ));
        }

        Ok(PipelineArgs {
            name,
            generics,
            args,
            context_names,
            external_names,
            error_ty,
            break_ty,
            reset_on_break,
            constructor_manual,
            stats,
            extensible,
            extends,
            disable,
        })
    }
}

fn extract_stages(module: &mut ItemMod) -> Vec<ItemFn> {
    let mut stages = Vec::new();

    if let Some((_, items)) = &mut module.content {
        for item in items.iter_mut() {
            if let syn::Item::Fn(func) = item
                && func.attrs.iter().any(is_stage_attr)
            {
                stages.push(func.clone());
            }
        }
    }

    stages
}

use proc_macro2::Span;
use std::collections::{HashMap, HashSet};
use syn::parse::Parser;
use syn::punctuated::Punctuated;

/// Infers the types of multiple context parameters for a `#[pipeline]`.
///
/// Given all stage functions (`stages`) and the list of declared context names
/// from `context = "..."` (`context_names`), this:
///
/// - **Normalizes** parameter idents before matching to the context list
///   (so `_db` matches `db`) using `normalized_target_ident`.
/// - **Compares underlying element types** across all stages (i.e., it ignores
///   whether a parameter is `&T` or `&mut T`) to ensure consistency.
/// - **Escalates mutability**: if any stage takes a given context as `&mut T`,
///   the generated `compute` signature will use `&mut T` for that context;
///   otherwise it uses `&T`.
/// - On success, returns a vector of `(Ident, Type)` where `Type` is exactly the
///   reference type to appear in the `compute` signature (`&T` or `&mut T`).
/// - On failure, returns a **precise diagnostic** listing:
///     * any **missing** contexts (declared but not referenced by any stage), and
///     * any **type conflicts** where the **underlying** types differ across stages.
///
/// ### Notes
/// - “Underlying type” means: for a parameter typed `&T` or `&mut T`, we compare `T`.
/// - Mutability differences themselves are OK (handled via escalation); **type**
///   differences in `T` are not.
///
/// Inherited stages name context types through the base's aliases, so a type
/// taken from one is final and local spellings of it are left to the compiler.
///
/// Returns:
/// - `Ok(Vec<(Ident, Type)>)` on success,
/// - `Err(syn::Error)` with a detailed message on missing/conflicting contexts.
fn infer_context_types(
    stages: &[ItemFn],
    context_names: &[Ident],
    inherited: &Inherited,
) -> syn::Result<Vec<(Ident, Type)>> {
    use std::collections::{BTreeMap, BTreeSet};
    use syn::{FnArg, PatType, TypeReference};

    // Per-context accumulator
    struct Seen {
        underlying_types: BTreeSet<String>, // pretty-printed underlying types we've seen
        representative_underlying: Option<Type>,
        needs_mut: bool,
        from_base: bool,
    }

    let mut per_ctx: BTreeMap<String, Seen> = BTreeMap::new();
    for ctx in context_names {
        per_ctx.insert(
            ctx.to_string(),
            Seen {
                underlying_types: BTreeSet::new(),
                representative_underlying: None,
                needs_mut: false,
                from_base: false,
            },
        );
    }

    // Walk stages and collect type info for each context
    for stage in stages {
        let is_inherited = inherited.paths.contains_key(&stage.sig.ident.to_string());
        for input in &stage.sig.inputs {
            if let FnArg::Typed(PatType {
                attrs,
                pat,
                ty: pty,
                ..
            }) = input
                && let syn::Pat::Ident(pat_ident) = &**pat
            {
                let target = normalized_target_ident(attrs, &pat_ident.ident);
                let key = target.to_string();
                if let Some(seen) = per_ctx.get_mut(&key) {
                    let (under_ty, is_mut) = match pty.as_ref() {
                        Type::Reference(TypeReference {
                            elem, mutability, ..
                        }) => ((**elem).clone(), mutability.is_some()),
                        other => (other.clone(), false),
                    };

                    if is_mut {
                        seen.needs_mut = true;
                    }
                    if seen.from_base && !is_inherited {
                        continue;
                    }
                    seen.from_base |= is_inherited;

                    // Canonicalize the pretty-printed type to reduce false mismatches due to whitespace.
                    let ty_str = quote!(#under_ty)
                        .to_string()
                        .replace(char::is_whitespace, "");
                    seen.underlying_types.insert(ty_str);

                    if seen.representative_underlying.is_none() {
                        seen.representative_underlying = Some(under_ty);
                    }
                }
            }
        }
    }

    // Build result or a precise error
    let mut missing: Vec<String> = Vec::new();
    let mut conflicts: Vec<(String, Vec<String>)> = Vec::new();

    for (ctx_name, seen) in &per_ctx {
        if seen.representative_underlying.is_none() {
            missing.push(ctx_name.clone());
            continue;
        }
        if seen.underlying_types.len() > 1 {
            conflicts.push((
                ctx_name.clone(),
                seen.underlying_types.iter().cloned().collect(),
            ));
        }
    }

    if !missing.is_empty() || !conflicts.is_empty() {
        let mut msg = String::new();
        if !missing.is_empty() {
            msg.push_str("Missing context parameters (not referenced by any stage): ");
            msg.push_str(&missing.join(", "));
            msg.push('\n');
        }
        if !conflicts.is_empty() {
            msg.push_str("Context type inconsistencies detected:\n");
            for (name, tys) in conflicts {
                msg.push_str(&format!(
                    "  - {name}: seen underlying types [{}]\n",
                    tys.join(", ")
                ));
            }
            msg.push_str(
                "Underlying types must match across all stages (mutability may differ).\n",
            );
        }
        return Err(syn::Error::new(proc_macro2::Span::call_site(), msg));
    }

    // Everything consistent: produce the final (& or &mut) context parameter list
    let mut out = Vec::new();
    for ctx in context_names {
        let seen = per_ctx.get(&ctx.to_string()).expect("ctx tracked");
        let under = seen
            .representative_underlying
            .as_ref()
            .expect("validated above");
        let built_ty: Type = if seen.needs_mut {
            syn::parse_quote! { &mut #under }
        } else {
            syn::parse_quote! { & #under }
        };
        out.push((ctx.clone(), built_ty));
    }

    Ok(out)
}

fn collect_fields(
    stages: &[ItemFn],
    context_names: &[Ident],
) -> (Vec<(Ident, Type)>, Vec<Ident>, Vec<String>) {
    let mut fields_map = HashMap::new();

    for stage in stages {
        for input in &stage.sig.inputs {
            if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input
                && let syn::Pat::Ident(pat_ident) = &**pat
            {
                let target = normalized_target_ident(attrs, &pat_ident.ident);
                // Skip any context parameters
                if context_names.contains(&target) {
                    continue;
                }

                // Determine the pipeline field name to bind to:
                //   - prefer #[rename(...)]
                //   - else use the parameter's local name
                let target_ident = normalized_target_ident(attrs, &pat_ident.ident);

                // Extract the underlying type (dereference references)
                let ty = match &**ty {
                    Type::Reference(type_ref) => (*type_ref.elem).clone(),
                    _ => (**ty).clone(),
                };

                fields_map
                    .entry(target_ident.to_string())
                    .or_insert((target_ident, ty));
            }
        }
    }

    let mut fields: Vec<(Ident, Type)> = fields_map.values().cloned().collect();
    fields.sort_by_key(|f| f.0.to_string());

    let field_names = fields.iter().map(|(ident, _)| ident.clone()).collect();
    let pipeline_vars = fields.iter().map(|(ident, _)| ident.to_string()).collect();

    (fields, field_names, pipeline_vars)
}

/// Build an optional PhantomData field/init to keep generic params "used".
fn build_phantom_tokens(generics: &syn::Generics) -> (TokenStream2, TokenStream2) {
    if generics.params.is_empty() {
        return (quote! {}, quote! {});
    }
    let mut args: Vec<TokenStream2> = Vec::new();
    for p in &generics.params {
        match p {
            syn::GenericParam::Lifetime(lt) => {
                let lt = &lt.lifetime;
                args.push(quote! { &#lt () });
            }
            syn::GenericParam::Type(ty) => {
                let id = &ty.ident;
                args.push(quote! { #id });
            }
            syn::GenericParam::Const(k) => {
                let id = &k.ident;
                // encode const params in the type position
                args.push(quote! { [(); #id] });
            }
        }
    }
    let field = quote! {
        __phantom: ::core::marker::PhantomData<fn(#(#args),*)>,
    };
    let init = quote! {
        __phantom: ::core::marker::PhantomData
    };
    (field, init)
}

fn generate_struct(
    pipeline_name: &Ident,
    generics: Option<&syn::Generics>,
    fields: &[(Ident, Type)],
    pipeline_vars: &[String],
    private_fields: &HashSet<String>,
    stats: bool,
    main_crate_ident: &Ident,
) -> proc_macro2::TokenStream {
    let g = generics.cloned().unwrap_or_default();
    let (_impl_g, _ty_g, where_clause) = g.split_for_impl();
    let vars_len = pipeline_vars.len();
    // `args` (constructor config) and `#[state]` (per-stage-private scratch) are
    // pipeline-internal, so they're emitted *without* `pub`: stage bodies and the
    // generated constructor reach them (same module), but downstream code can't.
    // Stage outputs and `external` inputs stay `pub` so callers read results and
    // feed inputs.
    let field_defs: Vec<TokenStream2> = fields
        .iter()
        .map(|(ident, ty)| {
            if private_fields.contains(&ident.to_string()) {
                quote! { #ident: #ty }
            } else {
                quote! { pub #ident: #ty }
            }
        })
        .collect();

    let (phantom_field, _phantom_init) = build_phantom_tokens(&g);

    // Optional per-stage stats state (private; `#[pipeline(stats)]`).
    let stats_fields = if stats {
        quote! {
            __stage_stats: ::std::vec::Vec<#main_crate_ident::StageStats>,
            __stats_enabled: bool,
            __stats_since: ::core::option::Option<::std::time::Instant>,
        }
    } else {
        quote! {}
    };

    quote! {
        pub struct #pipeline_name #g #where_clause {
            pub pipeline_vars: [&'static str; #vars_len],
            #(#field_defs,)*
            #stats_fields
            #phantom_field
        }
    }
}

#[allow(clippy::too_many_arguments)]
fn generate_impl(
    pipeline_name: &Ident,
    generics: Option<&syn::Generics>,
    constructor_args: &[Ident],
    fields: &[(Ident, Type)],
    compute_calls: &[proc_macro2::TokenStream],
    field_names: &[Ident],
    puml_content: &str, // Receive the PUML content
    diagram_json: &str, // pre-rendered diagram spec JSON
    html_diagram: &str, // pre-rendered HTML page
    context_params: &[(Ident, Type)],
    output_vars: &HashSet<String>,
    prev_slots: &HashSet<String>,
    error_ty: &Type,
    break_ty: Option<&Type>,
    main_crate_ident: &Ident,
    constructor_manual: bool,
    stats: bool,
    stage_names: &[String],
) -> proc_macro2::TokenStream {
    let g = generics.cloned().unwrap_or_default();
    let (impl_generics, ty_generics, where_clause) = g.split_for_impl();
    let (phantom_field, phantom_init) = build_phantom_tokens(&g);
    let _ = phantom_field; // field already emitted in struct; only need init here

    let constructor_params: Vec<_> = constructor_args
        .iter()
        .filter_map(|ident| {
            fields
                .iter()
                .find(|(field_ident, _)| field_ident == ident)
                .map(|(ident, ty)| quote! { #ident: #ty })
        })
        .collect();

    let constructor_inits: Vec<_> = fields
        .iter()
        .map(|(ident, _)| {
            if constructor_args.contains(ident) {
                quote! { #ident }
            } else {
                quote! { #ident: Default::default() }
            }
        })
        .collect();

    let pipeline_vars_init = field_names
        .iter()
        .map(|ident| {
            let name = ident.to_string();
            quote! { #name }
        })
        .collect::<Vec<_>>();

    // --- Constructor generation ----------------------------------------------
    // `new()` Default-initializes every non-arg field, so bound each such field
    // type by `Default`. For a concrete type this yields a clean
    // "`T: Default` is not satisfied" error (pointing the user at implementing
    // Default or `constructor = "manual"`) instead of one buried in the struct
    // literal; for a generic pipeline it propagates the real bound.
    let mut default_bound_types: Vec<Type> = Vec::new();
    {
        let mut seen: Vec<String> = Vec::new();
        for (ident, ty) in fields {
            if constructor_args.contains(ident) {
                continue;
            }
            let key = quote!(#ty).to_string();
            if !seen.contains(&key) {
                seen.push(key);
                default_bound_types.push(ty.clone());
            }
        }
    }
    let default_bounds: Vec<TokenStream2> = default_bound_types
        .iter()
        .map(|ty| quote! { #ty: ::core::default::Default })
        .collect();
    let new_where = if default_bounds.is_empty() {
        quote! {}
    } else {
        quote! { where #(#default_bounds),* }
    };

    // Optional per-stage stats: the `new()` initializer for the stats fields,
    // and the accessor methods. Names are baked in registration order so the
    // indices match those `compute()` uses.
    let stats_init = if stats {
        let entries = stage_names.iter().map(|n| {
            quote! {
                #main_crate_ident::StageStats {
                    name: #n.into(),
                    ran: 0,
                    skipped: 0,
                    time: ::std::time::Duration::ZERO,
                }
            }
        });
        quote! {
            __stage_stats: ::std::vec![ #(#entries),* ],
            __stats_enabled: false,
            __stats_since: ::core::option::Option::None,
        }
    } else {
        quote! {}
    };

    let stats_methods = if stats {
        quote! {
            /// Enable or disable per-stage stats recording. Off by default; when
            /// off, `compute()` writes no counters and reads no clock.
            pub fn collect_stats(&mut self, enable: bool) -> &mut Self {
                self.__stats_enabled = enable;
                self
            }
            /// Per-stage counters (registration order) as a borrowed slice.
            pub fn stats(&self) -> &[#main_crate_ident::StageStats] {
                &self.__stage_stats
            }
            /// Zero every stage's counters and start a fresh measurement window.
            pub fn reset_stats(&mut self) {
                for s in &mut self.__stage_stats {
                    s.ran = 0;
                    s.skipped = 0;
                    s.time = ::std::time::Duration::ZERO;
                }
                self.__stats_since = ::core::option::Option::Some(::std::time::Instant::now());
            }
            /// Monotonic time since the last `reset_stats` (`None` if never reset).
            pub fn stats_age(&self) -> ::core::option::Option<::std::time::Duration> {
                self.__stats_since.map(|t| t.elapsed())
            }
        }
    } else {
        quote! {}
    };

    // `constructor = "manual"` suppresses the generated `new()`/`Default` so the
    // caller can write their own (e.g. for a field whose type is not `Default`).
    let new_fn = if constructor_manual {
        quote! {}
    } else {
        quote! {
            pub fn new(#(#constructor_params),*) -> Self #new_where {
                Self {
                    pipeline_vars: [#(#pipeline_vars_init),*],
                    #(#constructor_inits,)*
                    #stats_init
                    #phantom_init
                }
            }
        }
    };

    // A pipeline with no `args` (and an auto constructor) is fully Default-init,
    // so expose `Default` too — this also satisfies `clippy::new_without_default`.
    let default_impl = if !constructor_manual && constructor_args.is_empty() {
        let mut preds: Vec<TokenStream2> = Vec::new();
        if let Some(wc) = g.where_clause.as_ref() {
            for p in &wc.predicates {
                preds.push(quote! { #p });
            }
        }
        preds.extend(default_bounds.iter().cloned());
        let default_where = if preds.is_empty() {
            quote! {}
        } else {
            quote! { where #(#preds),* }
        };
        quote! {
            impl #impl_generics ::core::default::Default for #pipeline_name #ty_generics
                #default_where
            {
                fn default() -> Self { Self::new() }
            }
        }
    } else {
        quote! {}
    };

    // `reset_all` clears every output; the per-cycle reset skips `#[prev]`-read
    // slots, which are reset at their writer's position instead.
    let reset_for = |skip: &HashSet<String>| -> Vec<proc_macro2::TokenStream> {
        fields
            .iter()
            .filter(|(ident, _)| {
                let name = ident.to_string();
                output_vars.contains(&name) && !skip.contains(&name)
            })
            .map(|(ident, _)| {
                quote! {
                    #main_crate_ident::Reset::reset(&mut self.#ident)
                        .map_err(|e| -> #error_ty { e.into() })?;
                }
            })
            .collect()
    };
    let reset_calls = reset_for(&HashSet::new());
    let cycle_reset_calls = reset_for(prev_slots);

    // Convert PUML to literal
    let puml_literal = LitStr::new(puml_content, proc_macro2::Span::call_site());

    let diagram_json_lit = LitStr::new(diagram_json, proc_macro2::Span::call_site());
    let html_diagram_lit = LitStr::new(html_diagram, proc_macro2::Span::call_site());

    // Prepare compute method signature.  Multiple context parameters are supported.
    let compute_params = if !context_params.is_empty() {
        let params: Vec<_> = context_params
            .iter()
            .map(|(context_name, context_type)| quote! { #context_name: #context_type })
            .collect();
        quote! { &mut self, #(#params),* }
    } else {
        quote! { &mut self }
    };

    // Two different impls depending on whether break_ty is present
    if let Some(bt) = break_ty {
        quote! {

            impl #impl_generics #pipeline_name #ty_generics #where_clause {
                #new_fn
                /// Executes all stages in topological order, with early-exit support.
                pub fn compute(#compute_params) -> Result<::std::ops::ControlFlow<#bt>, #error_ty> {
                    #(#compute_calls)*
                    self.reset_cycle()?;
                    Ok(::std::ops::ControlFlow::Continue(()))
                }

                /// Clear the update flags on all mutated fields, including `#[prev]`-read slots.
                pub fn reset_all(&mut self) -> Result<(), #error_ty> {
                    #(#reset_calls)*
                    Ok(())
                }

                fn reset_cycle(&mut self) -> Result<(), #error_ty> {
                    #(#cycle_reset_calls)*
                    Ok(())
                }

                #stats_methods

                pub fn puml_diagram() -> &'static str {
                    #puml_literal
                }

                pub fn html_diagram() -> String {
                    #html_diagram_lit.to_string()
                }

                pub fn diagram_json() -> &'static str {
                    #diagram_json_lit
                }

                pub fn write_html_to_file<P: AsRef<std::path::Path>>(
                    file_path: P,
                ) -> std::io::Result<()> {
                    std::fs::write(file_path, Self::html_diagram())
                }
            }
            #default_impl
        }
    } else {
        quote! {
            impl #impl_generics #pipeline_name #ty_generics #where_clause {
                #new_fn

                /// Executes all stages in topological order.
                pub fn compute(#compute_params) -> Result<(), #error_ty> {
                    #(#compute_calls)*
                    self.reset_cycle()?;
                    Ok(())
                }

                /// Clear the update flags on all mutated fields, including `#[prev]`-read slots.
                pub fn reset_all(&mut self) -> Result<(), #error_ty> {
                    #(#reset_calls)*
                    Ok(())
                }

                fn reset_cycle(&mut self) -> Result<(), #error_ty> {
                    #(#cycle_reset_calls)*
                    Ok(())
                }

                #stats_methods

                pub fn puml_diagram() -> &'static str {
                    #puml_literal
                }

                pub fn html_diagram() -> String {
                    #html_diagram_lit.to_string()
                }

                pub fn diagram_json() -> &'static str {
                    #diagram_json_lit
                }

                pub fn write_html_to_file<P: AsRef<std::path::Path>>(
                    file_path: P,
                ) -> std::io::Result<()> {
                    std::fs::write(file_path, Self::html_diagram())
                }
            }
            #default_impl
        }
    }
}

/// Returns true if the provided type is `ControlFlow<..., ...>`.
fn is_controlflow_type(ty: &Type) -> bool {
    if let Type::Path(type_path) = ty
        && let Some(seg) = type_path.path.segments.last()
    {
        return seg.ident == "ControlFlow";
    }
    false
}

/// Returns true if the provided type is `Result<ControlFlow<..., ...>, E>`.
fn is_result_of_controlflow(ty: &Type) -> bool {
    use syn::{GenericArgument, PathArguments};
    let Type::Path(tp) = ty else {
        return false;
    };
    let Some(seg) = tp.path.segments.last() else {
        return false;
    };
    if seg.ident != "Result" {
        return false;
    }
    let PathArguments::AngleBracketed(args) = &seg.arguments else {
        return false;
    };
    if let Some(GenericArgument::Type(ok_ty)) = args.args.first() {
        return is_controlflow_type(ok_ty);
    }
    false
}

#[allow(clippy::too_many_arguments)]
fn generate_compute_calls(
    stages: &[ItemFn],
    context_names: &[Ident],
    mod_ident: &Ident,
    constructor_args: &[Ident],
    external_names: &[Ident],
    break_ty: Option<&Type>,
    reset_on_break: bool,
    stats: bool,
    error_ty: &Type,
    main_crate_ident: &Ident,
    inherited: &Inherited,
) -> syn::Result<(Vec<proc_macro2::TokenStream>, HashSet<String>)> {
    // Stage name -> its index into `__stage_stats` (module/registration order),
    // matching the init order built in `generate_impl`.
    let stage_index: HashMap<String, usize> = stages
        .iter()
        .enumerate()
        .map(|(i, s)| (s.sig.ident.to_string(), i))
        .collect();
    // Maps pipeline field -> stage that writes it
    let mut var_writers: HashMap<String, Ident> = HashMap::new();
    // Track span of each writer parameter for better unused-output errors
    let mut writer_spans: HashMap<String, Span> = HashMap::new();
    // Tracks all read variables and their first occurrence span
    let mut read_spans: HashMap<String, Span> = HashMap::new();
    let mut stage_infos: HashMap<Ident, StageInfo> = HashMap::new();
    let mut output_unused: HashSet<String> = HashSet::new();
    let mut input_unused: HashSet<String> = HashSet::new();
    // `#[state]` fields: per-stage-private, persistent, plain-`T`. Maps the state
    // field name -> the one stage that owns it. Not on the dataflow graph.
    let mut state_owners: HashMap<String, Ident> = HashMap::new();
    // Fields declared as externally-fed in the pipeline header via `external = "..."`.
    let external_inputs: HashSet<String> = external_names.iter().map(|i| i.to_string()).collect();

    // Collect read/write variables for each stage and detect duplicate writers
    for stage in stages {
        let mut input_vars = HashSet::new();
        let mut output_vars = HashSet::new();
        let mut prev_vars = HashSet::new();

        for input in &stage.sig.inputs {
            if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input
                && let syn::Pat::Ident(pat_ident) = &**pat
            {
                let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                let is_prev = has_prev_attr(attrs);
                if is_prev {
                    let is_shared_ref = matches!(
                        &**ty,
                        Type::Reference(syn::TypeReference {
                            mutability: None,
                            ..
                        })
                    );
                    let bad = if !is_shared_ref {
                        Some("must be a `&T` read")
                    } else if has_state_attr(attrs) {
                        Some("cannot be `#[state]` (state is off-graph)")
                    } else if has_unused_attr(attrs) {
                        Some("cannot be `#[unused]`")
                    } else if context_names.contains(&target_ident) {
                        Some("cannot be a context parameter")
                    } else if constructor_args.contains(&target_ident) {
                        Some("cannot be a constructor arg")
                    } else if external_inputs.contains(&target_ident.to_string()) {
                        Some("cannot be an `external` input (no stage writer)")
                    } else {
                        None
                    };
                    if let Some(why) = bad {
                        return Err(syn::Error::new(
                            input.span(),
                            format!("#[prev] parameter '{target_ident}' {why}"),
                        ));
                    }
                }
                // Skip any context parameter
                if context_names.contains(&target_ident) {
                    continue;
                }

                // Determine pipeline field name for this parameter
                let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                let var_name = target_ident.to_string();
                let is_unused = has_unused_attr(attrs);
                if is_prev {
                    prev_vars.insert(var_name.clone());
                }

                // `#[state]`: private, persistent, plain-`T` scratch owned by the
                // pipeline and mutated by exactly one stage. It is *not* a dataflow
                // slot, so it is kept out of var_writers/read_spans (exempt from the
                // single-writer, missing-producer, and needs-a-reader rules) and out
                // of the per-cycle reset.
                if has_state_attr(attrs) {
                    let is_mut_ref = matches!(
                        &**ty,
                        Type::Reference(syn::TypeReference { mutability, .. }) if mutability.is_some()
                    );
                    if !is_mut_ref {
                        return Err(syn::Error::new(
                            input.span(),
                            format!(
                                "#[state] parameter '{var_name}' must be `&mut T` \
                                 (read-only state is just an argument)"
                            ),
                        ));
                    }
                    if let Some(other) = state_owners.get(&var_name) {
                        return Err(syn::Error::new(
                            input.span(),
                            format!(
                                "state '{var_name}' is shared between stages '{other}' and '{}' \
                                 — state is private to one stage; use a Value<T> slot for shared \
                                 mutable data",
                                stage.sig.ident
                            ),
                        ));
                    }
                    state_owners.insert(var_name.clone(), stage.sig.ident.clone());
                    continue;
                }

                match &**ty {
                    // &mut: writer
                    Type::Reference(syn::TypeReference { mutability, .. }) => {
                        if mutability.is_some() {
                            // Mutable reference — variable is written
                            if let Some(existing_writer) = var_writers.get(&var_name) {
                                return Err(syn::Error::new(
                                    input.span(),
                                    format!(
                                        "variable '{}' is written by multiple stages: '{}' and '{}'",
                                        var_name, existing_writer, stage.sig.ident
                                    ),
                                ));
                            }
                            var_writers.insert(var_name.clone(), stage.sig.ident.clone());
                            writer_spans.insert(var_name.clone(), input.span());
                            output_vars.insert(var_name.clone());
                            if is_unused {
                                output_unused.insert(var_name.clone());
                            }
                        } else {
                            // Immutable reference — variable is read
                            if !is_prev {
                                input_vars.insert(var_name.clone());
                            }
                            read_spans.entry(var_name.clone()).or_insert(input.span());
                            if is_unused {
                                input_unused.insert(var_name.clone());
                            }
                        }
                    }
                    _ => {
                        // Non-reference => treat as read
                        input_vars.insert(var_name.clone());
                        read_spans.entry(var_name).or_insert(input.span());
                    }
                }
            }
        }

        if let Some(v) = prev_vars.intersection(&output_vars).next() {
            return Err(syn::Error::new(
                stage.sig.ident.span(),
                format!(
                    "stage '{}' both writes '{v}' and reads it as #[prev]",
                    stage.sig.ident
                ),
            ));
        }

        stage_infos.insert(
            stage.sig.ident.clone(),
            StageInfo {
                name: stage.sig.ident.clone(),
                inputs: input_vars,
                outputs: output_vars,
                prev_inputs: prev_vars,
                dependencies: HashSet::new(),
            },
        );
    }

    // A field declared `external = "..."` must not also be written by a stage —
    // that would contradict "fed from outside, produced by no stage".
    for ext in &external_inputs {
        if let Some(writer) = var_writers.get(ext) {
            return Err(syn::Error::new(
                writer_spans
                    .get(ext)
                    .copied()
                    .unwrap_or_else(Span::call_site),
                format!(
                    "variable '{ext}' is declared as an external input via `external = \"...\"` \
                     but is also written by stage '{writer}'; remove the external declaration or \
                     the writer"
                ),
            ));
        }
    }

    // Check for missing inputs: read variables not produced by any stage or passed via args/context
    for (read_var, span) in &read_spans {
        if input_unused.contains(read_var) || external_inputs.contains(read_var) {
            continue; // intentionally unused, or fed externally via `external = "..."`
        }
        let is_arg = constructor_args
            .iter()
            .any(|arg| arg == &format_ident!("{}", read_var));
        // With multiple context parameters, test membership in the list
        let is_ctx = context_names
            .iter()
            .any(|c| c == &format_ident!("{}", read_var));
        if !var_writers.contains_key(read_var) && !is_arg && !is_ctx {
            if let Some(writer) = inherited.disabled_writers.get(read_var) {
                return Err(syn::Error::new(
                    *span,
                    format!(
                        "variable '{read_var}' is read by stage '{}' but its writer '{writer}' is \
                         disabled; add a stage that writes it, declare it `external`, or disable \
                         its readers too",
                        first_reader(stages, read_var)
                    ),
                ));
            }
            return Err(syn::Error::new(
                *span,
                format!(
                    "variable '{}' is read but never produced by any stage or passed via constructor args/context",
                    read_var
                ),
            ));
        }
    }

    // A `#[state]` name is private to its owning stage: it must not collide with
    // a dataflow slot (read or written by any stage), nor with an arg / context /
    // external name. Each such clash would otherwise silently share one struct
    // field across incompatible roles.
    for (state_name, owner) in &state_owners {
        if let Some(writer) = var_writers.get(state_name) {
            return Err(syn::Error::new(
                writer_spans
                    .get(state_name)
                    .copied()
                    .unwrap_or_else(Span::call_site),
                format!(
                    "state '{state_name}' (stage '{owner}') collides with a slot written by \
                     stage '{writer}' — state is private to one stage; use a Value<T> slot for \
                     shared mutable data"
                ),
            ));
        }
        if let Some(span) = read_spans.get(state_name) {
            return Err(syn::Error::new(
                *span,
                format!(
                    "state '{state_name}' (stage '{owner}') collides with a slot read by another \
                     stage — state is private to one stage; use a Value<T> slot to share it"
                ),
            ));
        }
        let collides_with = if constructor_args
            .iter()
            .any(|a| &a.to_string() == state_name)
        {
            Some("a constructor arg")
        } else if context_names.iter().any(|c| &c.to_string() == state_name) {
            Some("a context parameter")
        } else if external_inputs.contains(state_name) {
            Some("an external input")
        } else {
            None
        };
        if let Some(kind) = collides_with {
            return Err(syn::Error::new(
                Span::call_site(),
                format!(
                    "state '{state_name}' (stage '{owner}') collides with {kind} of the same name"
                ),
            ));
        }
    }

    // Build dependencies between stages: writer -> reader for reads,
    // reader -> writer for #[prev] reads.
    let mut war_edges: Vec<(Ident, Ident)> = Vec::new();
    for stage_info in stage_infos.values_mut() {
        for input_var in &stage_info.inputs {
            if let Some(writer_func) = var_writers.get(input_var)
                && writer_func != &stage_info.name
            {
                stage_info.dependencies.insert(writer_func.clone());
            }
        }
        for prev_var in &stage_info.prev_inputs {
            let writer = var_writers
                .get(prev_var)
                .expect("missing-producer check ran; #[prev] rejects external/args/context");
            war_edges.push((writer.clone(), stage_info.name.clone()));
        }
    }
    for (writer, reader) in war_edges {
        stage_infos
            .get_mut(&writer)
            .expect("writer is a stage")
            .dependencies
            .insert(reader);
    }
    let prev_slots: HashSet<String> = stage_infos
        .values()
        .flat_map(|s| s.prev_inputs.iter().cloned())
        .collect();

    // Perform topological sort
    let order_map: HashMap<Ident, usize> = stages
        .iter()
        .enumerate()
        .map(|(idx, stage)| (stage.sig.ident.clone(), idx))
        .collect();
    let sorted_stages = topological_sort(&stage_infos, order_map)?;

    // Report unused outputs: variables written but never read by any stage
    let all_reads: std::collections::HashSet<String> = stage_infos
        .values()
        .flat_map(|s| s.inputs.iter().chain(&s.prev_inputs).cloned())
        .collect();
    for (var_name, writer_stage) in &var_writers {
        // An inherited output may have lost its reader to `disable`.
        if !all_reads.contains(var_name)
            && !output_unused.contains(var_name)
            && !inherited.paths.contains_key(&writer_stage.to_string())
            && let Some(span) = writer_spans.get(var_name)
        {
            return Err(syn::Error::new(
                *span,
                format!(
                    "variable '{}' is written by stage '{}' but never read by any stage",
                    var_name, writer_stage
                ),
            ));
        }
    }

    // Generate function calls in sorted order
    let mut compute_calls = Vec::new();
    for stage_name in sorted_stages {
        let stage_info = &stage_infos[&stage_name];
        let stage = stages
            .iter()
            .find(|s| s.sig.ident == stage_info.name)
            .expect("Stage function not found");

        let stage_path = match inherited.paths.get(&stage_name.to_string()) {
            Some(path) => path.clone(),
            None => quote! { #mod_ident::#stage_name },
        };

        let args = stage
            .sig
            .inputs
            .iter()
            .map(|input| {
                if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input {
                    if let syn::Pat::Ident(pat_ident) = &**pat {
                        // Determine whether the parameter is mutable or not
                        let is_mut = matches!(
                            &**ty,
                            Type::Reference(syn::TypeReference { mutability, .. })
                                if mutability.is_some()
                        );
                        let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                        // Context param is passed through as-is
                        if context_names.contains(&target_ident) {
                            return quote! { #target_ident };
                        }

                        // Use pipeline field name
                        let target_ident = normalized_target_ident(attrs, &pat_ident.ident);

                        if is_mut {
                            quote! { &mut self.#target_ident }
                        } else {
                            quote! { &self.#target_ident }
                        }
                    } else {
                        quote! {}
                    }
                } else {
                    quote! {}
                }
            })
            .collect::<Vec<_>>();

        let pre_resets: Vec<_> = stage
            .sig
            .inputs
            .iter()
            .filter_map(|input| {
                let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input else {
                    return None;
                };
                let syn::Pat::Ident(pat_ident) = &**pat else {
                    return None;
                };
                let is_mut = matches!(
                    &**ty,
                    Type::Reference(syn::TypeReference {
                        mutability: Some(_),
                        ..
                    })
                );
                let target = normalized_target_ident(attrs, &pat_ident.ident);
                (is_mut
                    && !context_names.contains(&target)
                    && !has_state_attr(attrs)
                    && !has_skip_clear_attr(attrs)
                    && prev_slots.contains(&target.to_string()))
                .then(|| {
                    quote! {
                        #main_crate_ident::Reset::reset(&mut self.#target)
                            .map_err(|e| -> #error_ty { e.into() })?;
                    }
                })
            })
            .collect();

        // Build call based on return type, with optional ControlFlow handling.
        let call = match &stage.sig.output {
            syn::ReturnType::Default => {
                quote! { #stage_path(#(#args),*); }
            }
            syn::ReturnType::Type(_, ty) => {
                if is_result_of_controlflow(ty) {
                    // Ensure break_ty is present
                    if break_ty.is_none() {
                        return Err(syn::Error::new(
                            ty.span(),
                            "stage returns ControlFlow but pipeline has no `controlflow_break=\"...\"` type declared",
                        ));
                    }
                    let break_cleanup = if reset_on_break {
                        quote! { self.reset_cycle()?; }
                    } else {
                        quote! {}
                    };
                    quote! {
                        match #stage_path(#(#args),*)? {
                            ::std::ops::ControlFlow::Continue(()) => {},
                            ::std::ops::ControlFlow::Break(b) => {
                                #break_cleanup
                                return Ok(::std::ops::ControlFlow::Break(b));
                            }
                        }
                    }
                } else if is_controlflow_type(ty) {
                    if break_ty.is_none() {
                        return Err(syn::Error::new(
                            ty.span(),
                            "stage returns ControlFlow but pipeline has no `controlflow_break=\"...\"` type declared",
                        ));
                    }
                    let break_cleanup = if reset_on_break {
                        quote! { self.reset_cycle()?; }
                    } else {
                        quote! {}
                    };
                    quote! {
                        match #stage_path(#(#args),*) {
                            ::std::ops::ControlFlow::Continue(()) => {},
                            ::std::ops::ControlFlow::Break(b) => {
                                #break_cleanup
                                return Ok(::std::ops::ControlFlow::Break(b));
                            }
                        }
                    }
                } else if is_result_type(ty) {
                    quote! { #stage_path(#(#args),*)?; }
                } else {
                    quote! { #stage_path(#(#args),*); }
                }
            }
        };

        // Wrap with an optional skip guard (`#[stage(skip_when_clean)]`) and
        // optional stats recording (`#[pipeline(stats)]`).
        let ix = stage_index[&stage_name.to_string()];

        // `ran += 1` is recorded before the call so a stage that early-returns
        // (ControlFlow::Break) still counts as run; `time` is added after.
        let recorded = if stats {
            quote! {
                if self.__stats_enabled {
                    self.__stage_stats[#ix].ran += 1;
                    let __t = ::std::time::Instant::now();
                    #call
                    self.__stage_stats[#ix].time += __t.elapsed();
                } else {
                    #call
                }
            }
        } else {
            quote! { #call }
        };

        let wrapped = if stage_is_skip_when_clean(stage) {
            let dirty = dirty_check_idents(stage, context_names, constructor_args);
            if dirty.is_empty() {
                return Err(syn::Error::new(
                    stage.sig.ident.span(),
                    format!(
                        "#[stage(skip_when_clean)] stage '{}' reads no dirty-trackable input \
                         (only args/context); it would never run",
                        stage.sig.ident
                    ),
                ));
            }
            let checks = dirty.iter().map(|f| quote! { self.#f.is_updated() });
            let skip_record = if stats {
                quote! { if self.__stats_enabled { self.__stage_stats[#ix].skipped += 1; } }
            } else {
                quote! {}
            };
            quote! {
                if #(#checks)||* {
                    #recorded
                } else {
                    #skip_record
                }
            }
        } else {
            recorded
        };

        compute_calls.push(quote! { #(#pre_resets)* #wrapped });
    }

    if !inherited.paths.is_empty() {
        // A base slot type may offer `is_updated()` only through the trait,
        // which need not be imported where the derived pipeline is defined.
        compute_calls.insert(
            0,
            quote! {
                #[allow(unused_imports)]
                use #main_crate_ident::Updated as _;
            },
        );
    }

    Ok((compute_calls, prev_slots))
}

/// Name of the first stage that reads `var`, for diagnostics.
fn first_reader(stages: &[ItemFn], var: &str) -> String {
    stages
        .iter()
        .find(|s| {
            s.sig.inputs.iter().any(|input| {
                matches!(input, FnArg::Typed(PatType { attrs, pat, .. })
                    if matches!(&**pat, syn::Pat::Ident(p)
                        if normalized_target_ident(attrs, &p.ident) == var))
            })
        })
        .map(|s| s.sig.ident.to_string())
        .unwrap_or_default()
}

/// Returns true if the provided type is a `Result<_, _>`.
fn is_result_type(ty: &Type) -> bool {
    if let Type::Path(type_path) = ty
        && let Some(segment) = type_path.path.segments.last()
    {
        return segment.ident == "Result";
    }
    false
}

/// Whether a stage fn is marked `#[stage(skip_when_clean)]`.
fn stage_is_skip_when_clean(func: &ItemFn) -> bool {
    func.attrs.iter().any(|attr| {
        if !is_stage_attr(attr) {
            return false;
        }
        let mut found = false;
        let _ = attr.parse_nested_meta(|meta| {
            if meta.path.is_ident("skip_when_clean") {
                found = true;
            }
            Ok(())
        });
        found
    })
}

/// Read-input fields whose dirtiness gates a `skip_when_clean` stage: every `&T`
/// input that is a slot (internal or external), excluding `args` (plain `T`, no
/// dirty bit) and context. Respects `#[rename]`.
fn dirty_check_idents(
    stage: &ItemFn,
    context_names: &[Ident],
    constructor_args: &[Ident],
) -> Vec<Ident> {
    let mut out: Vec<Ident> = Vec::new();
    for input in &stage.sig.inputs {
        if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input
            && let syn::Pat::Ident(pat_ident) = &**pat
        {
            let target = normalized_target_ident(attrs, &pat_ident.ident);
            if context_names.contains(&target) {
                continue;
            }
            // Only read inputs (&T); &mut (outputs / #[state]) aren't triggers.
            let is_mut = matches!(
                &**ty,
                Type::Reference(syn::TypeReference { mutability, .. }) if mutability.is_some()
            );
            if is_mut {
                continue;
            }
            // args are plain `T` constants — no dirty bit to check.
            if constructor_args.contains(&target) {
                continue;
            }
            if !out.contains(&target) {
                out.push(target);
            }
        }
    }
    out
}

/// Collects the field names of `#[state]` parameters (`&mut T` carrying
/// `#[state]`), respecting `#[rename]`. These become private struct fields.
fn collect_state_names(stages: &[ItemFn], context_names: &[Ident]) -> HashSet<String> {
    let mut names = HashSet::new();
    for stage in stages {
        for input in &stage.sig.inputs {
            if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input
                && let syn::Pat::Ident(pat_ident) = &**pat
            {
                let target = normalized_target_ident(attrs, &pat_ident.ident);
                if context_names.contains(&target) {
                    continue;
                }
                if let Type::Reference(type_ref) = &**ty
                    && type_ref.mutability.is_some()
                    && has_state_attr(attrs)
                {
                    names.insert(target.to_string());
                }
            }
        }
    }
    names
}

/// Collects the names of variables that are written (i.e. passed as `&mut`) in any stage.
fn collect_outputs(
    stages: &[ItemFn],
    context_names: &[Ident],
) -> std::collections::HashSet<String> {
    use std::collections::HashSet;
    let mut outputs = HashSet::new();
    for stage in stages {
        for input in &stage.sig.inputs {
            if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input
                && let syn::Pat::Ident(pat_ident) = &**pat
            {
                let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                // Skip context parameters
                if context_names.iter().any(|name| name == &target_ident) {
                    continue;
                }
                if let Type::Reference(type_ref) = &**ty
                    && type_ref.mutability.is_some()
                {
                    // skip resettable fields marked #[skip_reset]
                    if has_skip_clear_attr(attrs) {
                        continue;
                    }
                    // #[state] is plain `T`, owned across cycles — never reset.
                    if has_state_attr(attrs) {
                        continue;
                    }
                    // existing: get the pipeline field name (respect #[rename])
                    let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                    outputs.insert(target_ident.to_string());
                }
            }
        }
    }
    outputs
}

struct StageInfo {
    name: Ident,
    inputs: HashSet<String>,
    #[allow(dead_code)]
    outputs: HashSet<String>,
    prev_inputs: HashSet<String>,
    dependencies: HashSet<Ident>,
}

fn topological_sort(
    stages: &HashMap<Ident, StageInfo>,
    order_map: HashMap<Ident, usize>,
) -> syn::Result<Vec<Ident>> {
    // in-degree of each node
    let mut indegree = HashMap::new();
    // adjacency: stage -> dependents
    let mut adj = HashMap::<Ident, Vec<Ident>>::new();
    for (name, info) in stages {
        indegree.insert(name.clone(), info.dependencies.len());
        for dep in &info.dependencies {
            adj.entry(dep.clone()).or_default().push(name.clone());
        }
    }

    // initial zero-in-degree nodes
    let mut zeros: Vec<Ident> = stages
        .keys()
        .filter(|k| indegree[*k] == 0)
        .cloned()
        .collect();

    let mut result = Vec::new();
    while !zeros.is_empty() {
        // pick the earliest-defined stage
        zeros.sort_by_key(|id| order_map[id]);
        let node = zeros.remove(0);
        result.push(node.clone());
        if let Some(children) = adj.get(&node) {
            for child in children {
                let e = indegree.get_mut(child).unwrap();
                *e -= 1;
                if *e == 0 {
                    zeros.push(child.clone());
                }
            }
        }
    }
    if result.len() != stages.len() {
        return Err(syn::Error::new(
            Span::call_site(),
            "Cycle detected in stage dependencies",
        ));
    }
    Ok(result)
}

fn generate_puml(stages: &[ItemFn], context_names: &[Ident]) -> String {
    use std::collections::HashSet;

    let mut puml = String::new();
    puml.push_str("@startuml\n");
    puml.push_str("skinparam linetype ortho\n");
    puml.push_str("left to right direction\n");

    // Define styles for variables and stages using correct syntax
    puml.push_str("skinparam class {\n");
    puml.push_str("    stereotype {\n");
    puml.push_str("        \"<<Variable>>\" {\n");
    puml.push_str("            Shape ellipse\n");
    puml.push_str("            BackgroundColor LightBlue\n");
    puml.push_str("        }\n");
    puml.push_str("        \"<<Stage>>\" {\n");
    puml.push_str("            Shape rectangle\n");
    puml.push_str("            BackgroundColor LightGreen\n");
    puml.push_str("        }\n");
    puml.push_str("    }\n");
    puml.push_str("}\n");

    // Map variable names to their types
    let mut variables = HashSet::new();

    for stage in stages {
        let stage_name = stage.sig.ident.to_string();
        puml.push_str(&format!("class {} <<Stage>>\n", stage_name));

        for input in &stage.sig.inputs {
            if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input
                && let syn::Pat::Ident(pat_ident) = &**pat
            {
                let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                // Skip context parameters and off-graph #[state] fields.
                if context_names.iter().any(|name| name == &target_ident) || has_state_attr(attrs) {
                    continue;
                }
                let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                let var_name = target_ident.to_string();
                let puml_var_name = format!("${}", var_name);

                if variables.insert(var_name.clone()) {
                    puml.push_str(&format!("class \"{}\" <<Variable>>\n", puml_var_name));
                }

                let is_mut = matches!(&**ty, Type::Reference(syn::TypeReference { mutability, .. }) if mutability.is_some());
                if is_mut {
                    puml.push_str(&format!("{} --> \"{}\"\n", stage_name, puml_var_name));
                } else if has_prev_attr(attrs) {
                    puml.push_str(&format!(
                        "\"{}\" ..> {} : prev\n",
                        puml_var_name, stage_name
                    ));
                } else {
                    puml.push_str(&format!("\"{}\" --> {}\n", puml_var_name, stage_name));
                }
            }
        }
    }

    puml.push_str("@enduml\n");
    puml
}

/// Build the `pipeline-diagram` JSON spec for a pipeline (see `pipeline-diagram`
/// for the shape). The runtime graph builds the same shape independently.
fn generate_diagram_json(
    pipeline_name: &str,
    stages: &[ItemFn],
    context_names: &[Ident],
) -> String {
    use pipeline_diagram::{Edge, Group, Node};
    use std::collections::HashSet;

    let mut nodes = Vec::new();
    let mut edges = Vec::new();
    let mut variables = HashSet::new();

    for stage in stages {
        let stage_name = stage.sig.ident.to_string();
        nodes.push(Node {
            id: stage_name.clone(),
            label: stage_name.clone(),
            group: Group::Stage,
            full_label: Some(format!("Stage: {stage_name}")),
        });

        for input in &stage.sig.inputs {
            if let FnArg::Typed(PatType { attrs, pat, ty, .. }) = input
                && let syn::Pat::Ident(pat_ident) = &**pat
            {
                let target_ident = normalized_target_ident(attrs, &pat_ident.ident);
                // Skip context parameters and off-graph #[state] fields.
                if context_names.iter().any(|name| name == &target_ident) || has_state_attr(attrs) {
                    continue;
                }
                let var_name = target_ident.to_string();
                let vis_var_name = format!("${var_name}");

                if variables.insert(var_name.clone()) {
                    nodes.push(Node {
                        id: vis_var_name.clone(),
                        label: var_name.clone(),
                        group: Group::Variable,
                        full_label: Some(format!("Variable: {var_name}")),
                    });
                }

                let is_mut = matches!(&**ty, Type::Reference(syn::TypeReference { mutability, .. }) if mutability.is_some());
                if is_mut {
                    edges.push(Edge::data(stage_name.clone(), vis_var_name));
                } else if has_prev_attr(attrs) {
                    edges.push(Edge::prev(vis_var_name, stage_name.clone()));
                } else {
                    edges.push(Edge::data(vis_var_name, stage_name.clone()));
                }
            }
        }
    }

    // `None`: the static diagram is baked at compile time, so a wall-clock
    // "generated at" stamp would only churn the build cache.
    pipeline_diagram::graph_json(pipeline_name, &nodes, &edges, None)
}

#[proc_macro_attribute]
pub fn stage(_attr: TokenStream, item: TokenStream) -> TokenStream {
    // Parse the function, remove `rename` attributes from parameters, and emit it unchanged.
    let mut func = parse_macro_input!(item as ItemFn);
    for input in func.sig.inputs.iter_mut() {
        if let FnArg::Typed(pat_type) = input {
            pat_type.attrs.retain(|attr| {
                let last = attr.path().segments.last().map(|s| &s.ident);
                last != Some(&Ident::new("rename", Span::call_site()))
                    && last != Some(&Ident::new("skip_reset", Span::call_site()))
                    && last != Some(&Ident::new("unused", Span::call_site()))
                    && last != Some(&Ident::new("state", Span::call_site()))
                    && last != Some(&Ident::new("prev", Span::call_site()))
            });
        }
    }
    TokenStream::from(quote! { #func })
}

fn is_stage_attr(attr: &syn::Attribute) -> bool {
    attr.path()
        .segments
        .last()
        .is_some_and(|seg| seg.ident == "stage")
}

fn has_skip_clear_attr(attrs: &[Attribute]) -> bool {
    attrs.iter().any(|attr| {
        // Detect both #[skip_reset] and namespaced forms like #[pipeline::skip_reset]
        attr.path()
            .segments
            .last()
            .is_some_and(|seg| seg.ident == "skip_reset")
    })
}

/// Detect `#[prev]` — a previous-epoch read, ordered before the slot's writer.
fn has_prev_attr(attrs: &[Attribute]) -> bool {
    attrs.iter().any(|attr| {
        attr.path()
            .segments
            .last()
            .is_some_and(|seg| seg.ident == "prev")
    })
}

fn has_unused_attr(attrs: &[Attribute]) -> bool {
    attrs.iter().any(|attr| {
        attr.path()
            .segments
            .last()
            .is_some_and(|seg| seg.ident == "unused")
    })
}

/// Detect `#[state]` — a per-stage-private, persistent, plain-`T` field the
/// pipeline owns and exactly one stage mutates (`&mut T`). Unlike a slot it is
/// not on the dataflow graph: never reset, never read by another stage.
fn has_state_attr(attrs: &[Attribute]) -> bool {
    attrs.iter().any(|attr| {
        attr.path()
            .segments
            .last()
            .is_some_and(|seg| seg.ident == "state")
    })
}

fn normalized_target_ident(attrs: &[Attribute], pat_ident: &Ident) -> Ident {
    if let Some(new_name) = get_rename_attr(attrs) {
        return format_ident!("{}", new_name);
    }
    let s = pat_ident.to_string();
    let trimmed = s.trim_start_matches('_');
    if trimmed.is_empty() {
        // Parameter is just "_" or "__": keep as-is so it won't accidentally
        // alias anything. Users can use #[rename="..."] if they want linkage.
        pat_ident.clone()
    } else {
        format_ident!("{}", trimmed)
    }
}

// Extracts #[rename = "field"] or #[rename("field")] into Some("field"), else None.
fn get_rename_attr(attrs: &[Attribute]) -> Option<String> {
    for attr in attrs {
        if !attr.path().is_ident("rename") {
            continue;
        }

        match &attr.meta {
            // #[rename = "field"]
            Meta::NameValue(MetaNameValue {
                value:
                    Expr::Lit(ExprLit {
                        lit: Lit::Str(s), ..
                    }),
                ..
            }) => {
                return Some(s.value());
            }
            // #[rename("field")]  (tokens are the inside of the parens)
            Meta::List(list) => {
                // Parse the token stream as a comma-separated list of literals and
                // take the first string literal.
                let parser = Punctuated::<Lit, syn::Token![,]>::parse_terminated;
                if let Ok(punct) = parser.parse2(list.tokens.clone())
                    && let Some(Lit::Str(s)) = punct.first()
                {
                    return Some(s.value());
                }
            }
            _ => {}
        }
    }
    None
}
