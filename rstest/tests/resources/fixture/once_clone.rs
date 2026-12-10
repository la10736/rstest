use rstest::{fixture, rstest};

#[fixture]
#[once(clone)]
fn once_fixture() -> Vec<u32> {
    eprintln!("Exec fixture() just once");
    vec![42]
}

#[rstest]
fn base(mut once_fixture: Vec<u32>) {
    once_fixture.push(1);
    assert_eq!(vec![42, 1], once_fixture);
}

#[rstest]
#[case(2)]
#[case(3)]
#[case(7)]
fn cases(mut once_fixture: Vec<u32>, #[case] value: u32) {
    once_fixture.push(value);
    assert_eq!(vec![42, value], once_fixture);
}
