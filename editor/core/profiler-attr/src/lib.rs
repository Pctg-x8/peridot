use proc_macro::{Span, TokenStream};
use quote::ToTokens;
use syn::{
    Block, BlockModifiers, Expr, ExprCall, ExprConst, ExprIf, ExprLit, ExprMethodCall, ExprPath,
    ExprReference, Ident, ItemFn, Lifetime, Lit, LitInt, LitStr, Local, LocalInit, LocalModifiers,
    Pat, PatIdent, PatType, Path, PathArguments, PathSegment, Stmt, Type, TypePath, TypeReference,
    parse::Parse,
    parse_macro_input,
    punctuated::Punctuated,
    spanned::Spanned,
    token::{And, Brace, Colon, Comma, Const, Dot, Else, Eq, If, Let, Paren, Semi},
};

struct InstrumentArgs {
    name: Option<LitStr>,
}
impl Parse for InstrumentArgs {
    fn parse(input: syn::parse::ParseStream) -> syn::Result<Self> {
        let mut args = Self { name: None };
        while !input.is_empty() {
            let la = input.lookahead1();
            if la.peek(Comma) {
                input.parse::<Comma>()?;
            } else {
                if args.name.is_some() {
                    return Err(input.error("multiple name specified"));
                }
                args.name = Some(input.parse::<LitStr>()?);
            }
        }
        Ok(args)
    }
}

#[proc_macro_attribute]
pub fn instrument(args: TokenStream, item: TokenStream) -> TokenStream {
    if !cfg!(feature = "active") {
        // activeじゃなければitemそのまま
        return item;
    }

    let mut input = parse_macro_input!(item as ItemFn);
    let mut args = parse_macro_input!(args as InstrumentArgs);

    let section_name_lit = Lit::Str(
        args.name
            .take()
            .unwrap_or_else(|| LitStr::new(&input.sig.ident.to_string(), input.span())),
    );
    let marker_ident = Ident::new(
        "__profiler_inline_instrument_marker",
        Span::call_site().into(),
    );
    let profiler_section_type = Type::Path(TypePath {
        attrs: Vec::new(),
        qself: None,
        path: Path {
            leading_colon: None,
            segments: Punctuated::from_iter([
                PathSegment {
                    ident: Ident::new("profiler", Span::call_site().into()),
                    arguments: PathArguments::None,
                },
                PathSegment {
                    ident: Ident::new("Section", Span::call_site().into()),
                    arguments: PathArguments::None,
                },
            ]),
        },
    });
    let define_section_type_stmt = Stmt::Local(Local {
        attrs: Vec::new(),
        let_token: Let::default(),
        modifiers: LocalModifiers::default(),
        pat: Pat::Type(PatType {
            attrs: Vec::new(),
            pat: Box::new(pat_single_ident(marker_ident.clone())),
            colon_token: Colon::default(),
            ty: Box::new(Type::Reference(TypeReference {
                attrs: Vec::new(),
                and_token: And::default(),
                lifetime: Some(Lifetime::new("'static", Span::call_site().into())),
                mutability: None,
                elem: Box::new(profiler_section_type),
            })),
        }),
        init: Some(LocalInit {
            eq_token: Eq::default(),
            expr: Box::new(Expr::Reference(ExprReference {
                attrs: Vec::new(),
                and_token: And::default(),
                mutability: None,
                expr: Box::new(Expr::Const(ExprConst {
                    attrs: Vec::new(),
                    const_token: Const::default(),
                    modifiers: BlockModifiers::default(),
                    block: block_one_expr(expr_profiler_create_section(Expr::Lit(ExprLit {
                        attrs: Vec::new(),
                        lit: section_name_lit,
                    }))),
                })),
            })),
            diverge: None,
        }),
        semi_token: Semi::default(),
    });
    let scope_guard_stmt = Stmt::Local(Local {
        attrs: Vec::new(),
        let_token: Let::default(),
        modifiers: LocalModifiers::default(),
        pat: pat_single_ident(Ident::new(
            "__profiler_instrument",
            Span::call_site().into(),
        )),
        init: Some(LocalInit {
            eq_token: Eq::default(),
            expr: Box::new(expr_profiler_create_section_scope(Expr::If(ExprIf {
                attrs: Vec::new(),
                if_token: If::default(),
                cond: Box::new(expr_profiler_is_profiler_active()),
                then_branch: block_one_expr(expr_profiler_emit_section_begin(
                    expr_profiler_get_instance(),
                    expr_local_var_read(marker_ident),
                )),
                else_branch: Some((
                    Else::default(),
                    Box::new(Expr::Lit(ExprLit {
                        attrs: Vec::new(),
                        lit: Lit::Int(LitInt::new("0", Span::call_site().into())),
                    })),
                )),
            }))),
            diverge: None,
        }),
        semi_token: Semi::default(),
    });
    input.block.stmts = [define_section_type_stmt, scope_guard_stmt]
        .into_iter()
        .chain(input.block.stmts)
        .collect();

    input.into_token_stream().into()
}

#[inline(always)]
fn pat_single_ident(ident: Ident) -> Pat {
    Pat::Ident(PatIdent {
        attrs: Vec::new(),
        by_ref: None,
        mutability: None,
        ident,
        subpat: None,
    })
}

#[inline(always)]
fn block_one_expr(expr: Expr) -> Block {
    Block {
        brace_token: Brace::default(),
        stmts: stmts_one_expr(expr),
    }
}

#[inline(always)]
fn stmts_one_expr(expr: Expr) -> Vec<Stmt> {
    vec![Stmt::Expr(expr, None)]
}

fn expr_local_var_read(ident: Ident) -> Expr {
    Expr::Path(ExprPath {
        attrs: Vec::new(),
        qself: None,
        path: Path {
            leading_colon: None,
            segments: Punctuated::from_iter([PathSegment {
                ident,
                arguments: PathArguments::None,
            }]),
        },
    })
}

fn expr_profiler_create_section(name: Expr) -> Expr {
    Expr::Call(ExprCall {
        attrs: Vec::new(),
        func: Box::new(Expr::Path(ExprPath {
            attrs: Vec::new(),
            qself: None,
            path: Path {
                leading_colon: None,
                segments: Punctuated::from_iter([
                    PathSegment {
                        ident: Ident::new("profiler", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                    PathSegment {
                        ident: Ident::new("Section", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                    PathSegment {
                        ident: Ident::new("new", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                ]),
            },
        })),
        paren_token: Paren::default(),
        args: Punctuated::from_iter([name]),
    })
}

fn expr_profiler_create_section_scope(section_id: Expr) -> Expr {
    Expr::Call(ExprCall {
        attrs: Vec::new(),
        func: Box::new(Expr::Path(ExprPath {
            attrs: Vec::new(),
            qself: None,
            path: Path {
                leading_colon: None,
                segments: Punctuated::from_iter([
                    PathSegment {
                        ident: Ident::new("profiler", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                    PathSegment {
                        ident: Ident::new("SectionScope", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                ]),
            },
        })),
        paren_token: Paren::default(),
        args: Punctuated::from_iter([section_id]),
    })
}

fn expr_profiler_is_profiler_active() -> Expr {
    Expr::Call(ExprCall {
        attrs: Vec::new(),
        func: Box::new(Expr::Path(ExprPath {
            attrs: Vec::new(),
            qself: None,
            path: Path {
                leading_colon: None,
                segments: Punctuated::from_iter([
                    PathSegment {
                        ident: Ident::new("profiler", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                    PathSegment {
                        ident: Ident::new("is_profiler_active", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                ]),
            },
        })),
        paren_token: Paren::default(),
        args: Punctuated::new(),
    })
}

fn expr_profiler_get_instance() -> Expr {
    Expr::Call(ExprCall {
        attrs: Vec::new(),
        func: Box::new(Expr::Path(ExprPath {
            attrs: Vec::new(),
            qself: None,
            path: Path {
                leading_colon: None,
                segments: Punctuated::from_iter([
                    PathSegment {
                        ident: Ident::new("profiler", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                    PathSegment {
                        ident: Ident::new("profiler", Span::call_site().into()),
                        arguments: PathArguments::None,
                    },
                ]),
            },
        })),
        paren_token: Paren::default(),
        args: Punctuated::new(),
    })
}

fn expr_profiler_emit_section_begin(receiver: Expr, marker_ident: Expr) -> Expr {
    Expr::MethodCall(ExprMethodCall {
        attrs: Vec::new(),
        receiver: Box::new(receiver),
        dot_token: Dot::default(),
        method: Ident::new("emit_section_begin", Span::call_site().into()),
        turbofish: None,
        paren_token: Paren::default(),
        args: Punctuated::from_iter([marker_ident]),
    })
}
