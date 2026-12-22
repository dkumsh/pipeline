#[test]
fn prev_misuse_is_rejected() {
    let t = trybuild::TestCases::new();
    t.compile_fail("tests/ui/prev_*.rs");
}

#[test]
fn extends_misuse_is_rejected() {
    let t = trybuild::TestCases::new();
    t.compile_fail("tests/ui/extends_*.rs");
}
