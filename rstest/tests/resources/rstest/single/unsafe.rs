use rstest::*;

#[rstest]
unsafe fn unsafe_test() {}

#[rstest]
#[case(42)]
unsafe fn unsafe_parameterized(#[case] value: u32) {
    assert_eq!(value, 42);
}
