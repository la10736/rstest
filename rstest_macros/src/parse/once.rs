use quote::{format_ident, ToTokens};
use syn::{visit_mut::VisitMut, Ident, ItemFn};

use crate::error::ErrorsVec;

use super::{
    arguments::OnceArg,
    just_once::{AttrBuilder, JustOnceFnAttributeExtractor, Validator},
};

pub(crate) fn extract_once(item_fn: &mut ItemFn) -> Result<Option<OnceArg>, ErrorsVec> {
    let mut extractor = JustOnceFnAttributeExtractor::<OnceBuilder>::new("once");

    extractor.visit_item_fn_mut(item_fn);
    extractor.take()
}

struct OnceBuilder;

impl AttrBuilder<ItemFn> for OnceBuilder {
    type Out = OnceArg;

    fn build(attr: syn::Attribute, _item_fn: &ItemFn) -> syn::Result<Self::Out> {
        if matches!(attr.meta, syn::Meta::Path(_)) {
            return Ok(OnceArg::Ref(attr));
        }
        match attr.parse_args::<Option<Ident>>()? {
            None => Ok(OnceArg::Ref(attr)),
            Some(clone) if clone == format_ident!("clone") => Ok(OnceArg::Clone(attr)),
            Some(invalid) => Err(syn::Error::new_spanned(
                invalid.to_token_stream(),
                format!("Invalid '{invalid}' #[once(...)] arg."),
            )),
        }
    }
}

impl Validator<ItemFn> for OnceBuilder {}

#[cfg(test)]
mod should {
    use super::*;
    use crate::test::{assert_eq, *};
    use rstest_test::assert_in;

    #[test]
    fn not_change_anything_if_no_once_attribute_found() {
        let mut item_fn: ItemFn = "#[other] fn f() -> u32 { 42 }".ast();
        let orig = item_fn.clone();

        let once = extract_once(&mut item_fn).unwrap();

        assert_eq!(orig, item_fn);
        assert!(once.is_none());
    }

    #[rstest]
    #[case::simple("#[once] fn f() -> u32 { 42 }", false)]
    #[case::empty_args("#[once()] fn f() -> u32 { 42 }", false)]
    #[case::clone("#[once(clone)] fn f() -> u32 { 42 }", true)]
    fn extract(#[case] item_fn: &str, #[case] is_clone: bool) {
        let mut item_fn: ItemFn = item_fn.ast();

        let once = extract_once(&mut item_fn).unwrap().unwrap();

        assert_eq!("fn f() -> u32 { 42 }".ast::<ItemFn>(), item_fn);
        assert_eq!(is_clone, matches!(once, OnceArg::Clone(_)));
    }

    #[rstest]
    #[case::invalid_arg(
        "#[once(other)] fn f() -> u32 { 42 }",
        "Invalid 'other' #[once(...)] arg."
    )]
    #[case::more_args("#[once(clone, other)] fn f() -> u32 { 42 }", "unexpected token")]
    #[case::more_than_once(
        "#[once] #[once(clone)] fn f() -> u32 { 42 }",
        "Cannot use #[once] more than once."
    )]
    fn raise_error(#[case] item_fn: &str, #[case] message: &str) {
        let mut item_fn: ItemFn = item_fn.ast();

        let err = extract_once(&mut item_fn).unwrap_err();

        assert_in!(format!("{err:?}"), message);
    }
}
