use cairo_lang_filesystem::db::{CrateConfiguration, CrateSettings, ExperimentalFeaturesConfig};
use cairo_lang_filesystem::ids::{
    CrateId, Directory, FileKind, FileLongId, SmolStrId, VirtualFile,
};
use cairo_lang_filesystem::set_crate_config;
use cairo_lang_utils::Intern;

use crate::db::RootDatabase;
use crate::diagnostics::get_diagnostics_as_string;

#[test]
fn test_diagnostics() {
    let mut db = RootDatabase::default();
    let db_ref = &mut db;
    let crate_id = CrateId::plain(db_ref, SmolStrId::from(db_ref, "bad_crate"));
    set_crate_config!(
        db_ref,
        crate_id,
        Some(CrateConfiguration::default_for_root(Directory::Real("no/such/path".into())))
    );

    assert_eq!(get_diagnostics_as_string(&db, None), "error: no/such/path/lib.cairo not found.\n");
}

fn diagnostics_for_virtual_crate(db: &mut RootDatabase, code: &str) -> String {
    let crate_id = CrateId::plain(db, SmolStrId::from(db, "test_crate"));
    let root = Directory::Virtual {
        files: [(
            "lib.cairo".into(),
            FileLongId::Virtual(VirtualFile {
                parent: None,
                name: SmolStrId::from(db, "lib.cairo"),
                content: SmolStrId::from(db, code),
                code_mappings: [].into(),
                kind: FileKind::Module,
                original_item_removed: false,
            })
            .intern(db),
        )]
        .into(),
        dirs: Default::default(),
    };
    let mut config = CrateConfiguration::default_for_root(root);
    config.settings = CrateSettings {
        experimental_features: ExperimentalFeaturesConfig { coupons: true, ..Default::default() },
        ..Default::default()
    };
    set_crate_config!(db, crate_id, Some(config));
    let crate_id = CrateId::plain(db, SmolStrId::from(db, "test_crate"));
    get_diagnostics_as_string(db, Some(vec![crate_id]))
}

#[test]
fn test_concrete_cycle_diagnostics_dedup_and_malformed_impls() {
    let mut db = RootDatabase::builder().detect_corelib().build().unwrap();

    // Multiple callers in different modules instantiate the same cyclic generic impl: diagnostics
    // should be reported once per crate, not duplicated per caller module.
    let diags = diagnostics_for_virtual_crate(
        &mut db,
        r#"
pub struct S {}
pub trait A<T> {
    fn f(x: T) -> S { Self::g(x) }
    fn g(x: T) -> S;
}
pub impl AGen<T> of A<T> {
    fn g(x: T) -> S { Self::f(x) }
}
mod caller1 {
    pub fn c1() -> super::S { super::AGen::<super::S>::f(super::S {}) }
}
mod caller2 {
    pub fn c2() -> super::S { super::AGen::<super::S>::f(super::S {}) }
}
"#,
    );
    assert_eq!(diags.matches("error[E3002]: Variable not dropped.").count(), 2, "{diags}");

    // Malformed impl with unknown type should not emit spurious E3002 ambiguity diagnostics.
    let malformed = diagnostics_for_virtual_crate(
        &mut db,
        r#"
trait A<T> {
    fn f(x: T) -> felt252 { Self::g(x) }
    fn g(x: T) -> felt252 { Self::f(x) }
}
impl Bad of A<UnknownType> {}
"#,
    );
    assert!(!malformed.contains("E3002"), "{malformed}");

    // User-declared `extern fn coupon_buy()` must not panic in concrete cycle analysis.
    let coupon_decl = diagnostics_for_virtual_crate(
        &mut db,
        r#"
#[allow(extern_outside_corelib)]
extern fn coupon_buy() nopanic;
fn main() { coupon_buy(); }
"#,
    );
    assert_eq!(coupon_decl, "");

    // Diamond call DAG of depth 30 reaching a concrete cycle must finish in linear time without
    // exponential blowup or duplicate diagnostics.
    let mut diamond = String::from(
        r#"
struct S {}
trait A<T> {
    fn f(x: T) -> S { Self::g(x) }
    fn g(x: T) -> S;
}
impl AGen<T> of A<T> {
    fn g(x: T) -> S { Self::f(x) }
}
fn leaf() -> S { AGen::<S>::f(S {}) }
"#,
    );
    for i in (0..30).rev() {
        let next = if i == 29 { "leaf".to_string() } else { format!("d{}", i + 1) };
        diamond.push_str(&format!(
            "fn d{i}(b: bool) -> S {{ if b {{ {next}(false) }} else {{ {next}(true) }} }}\n"
        ));
    }
    diamond = diamond.replace("leaf(false)", "leaf()").replace("leaf(true)", "leaf()");
    let diamond_diags = diagnostics_for_virtual_crate(&mut db, &diamond);
    assert_eq!(
        diamond_diags.matches("error[E3002]: Variable not dropped.").count(),
        2,
        "{diamond_diags}"
    );

    // Dead polymorphic recursion must not stack overflow in concrete cycle analysis.
    let poly = diagnostics_for_virtual_crate(
        &mut db,
        r#"
fn blowup<T, +Drop<T>, +Copy<T>>(x: T) {
    blowup((x, x));
}
fn unused() {
    blowup(1_felt252);
}
"#,
    );
    assert_eq!(poly, "");

    // Moved `+Destruct<T>` parameter of a generic recursive function whose destructor reaches a
    // concrete `nopanic` cycle must report E3008 rather than failing silently.
    let generic_cycle_destruct = diagnostics_for_virtual_crate(
        &mut db,
        r#"
struct A<T> { x: T }
trait Cycle<T> {
    fn f(x: T) nopanic { Self::g(x) }
    fn g(x: T) nopanic { Self::f(x) }
}
impl CycleGen<T> of Cycle<T> {}
impl ADestruct<T, +Drop<T>> of Destruct<A<T>> {
    fn destruct(self: A<T>) nopanic { let A { x } = self; CycleGen::<T>::f(x); }
}
fn rec<T, +Destruct<T>>(x: T) { rec(x); }
fn main() { rec(A { x: 1_felt252 }); }
"#,
    );
    assert!(
        generic_cycle_destruct
            .contains("error[E3008]: Call cycle of `nopanic` functions is not allowed."),
        "{generic_cycle_destruct}"
    );

    // Moved `+Destruct<T>` parameter of a concrete-only cycle whose destructor reaches a concrete
    // `nopanic` cycle must also report E3008.
    let concrete_cycle_destruct = diagnostics_for_virtual_crate(
        &mut db,
        r#"
struct A<T> { x: T }
trait Cycle<T> {
    fn f(x: T) nopanic { Self::g(x) }
    fn g(x: T) nopanic { Self::f(x) }
}
impl CycleGen<T> of Cycle<T> {}
impl ADestruct<T, +Drop<T>> of Destruct<A<T>> {
    fn destruct(self: A<T>) nopanic { let A { x } = self; CycleGen::<T>::f(x); }
}
trait B<T, +Destruct<T>> {
    fn f(x: T) -> felt252 { Self::g(x) }
    fn g(x: T) -> felt252;
}
impl BGen<T, +Destruct<T>> of B<T> {
    fn g(x: T) -> felt252 { Self::f(x) }
}
fn main() -> felt252 { BGen::<A<felt252>>::f(A { x: 1 }) }
"#,
    );
    assert!(
        concrete_cycle_destruct
            .contains("error[E3008]: Call cycle of `nopanic` functions is not allowed."),
        "{concrete_cycle_destruct}"
    );

    // Concrete cycle calling polymorphic recursion must not stack overflow and must still report
    // its concrete cycle diagnostics.
    let cycle_with_poly = diagnostics_for_virtual_crate(
        &mut db,
        r#"
struct S {}
fn blowup<T, +Drop<T>, +Copy<T>>(x: T) { blowup((x, x)); }
trait A<T> {
    fn f(x: T) -> felt252 { let res = Self::g(x); blowup(1_felt252); res }
    fn g(x: T) -> felt252;
}
impl AGen<T> of A<T> { fn g(x: T) -> felt252 { Self::f(x) } }
fn unused() -> felt252 { AGen::<S>::f(S {}) }
"#,
    );
    assert_eq!(
        cycle_with_poly.matches("error[E3002]: Variable not dropped.").count(),
        2,
        "{cycle_with_poly}"
    );

    // Mutual polymorphic recursion must not stack overflow.
    let mutual_poly = diagnostics_for_virtual_crate(
        &mut db,
        r#"
fn a<T, +Drop<T>, +Copy<T>>(x: T, c: bool) {
    if c { a((x, x), c); } else { b(x); }
}
fn b<T, +Drop<T>, +Copy<T>>(x: T) { a(x, true); }
fn unused() { a(1_felt252, true); }
"#,
    );
    assert_eq!(mutual_poly, "");

    // Branching polymorphic recursion must stay bounded and not explode exponentially.
    let branching_poly = diagnostics_for_virtual_crate(
        &mut db,
        r#"
fn branch_blowup<T, +Drop<T>, +Copy<T>>(x: T) {
    branch_blowup((x, x));
    branch_blowup((x, x, x));
}
fn unused() { branch_blowup(1_felt252); }
"#,
    );
    assert_eq!(branching_poly, "");

    // Polymorphic recursion via `coupon_buy` must stay bounded.
    let coupon_poly = diagnostics_for_virtual_crate(
        &mut db,
        r#"
#[allow(extern_outside_corelib)]
extern fn coupon_buy<T>() -> T nopanic;
#[allow(extern_outside_corelib)]
extern fn coupon_refund<T>(c: T) nopanic;
fn poly<T, +Drop<T>, +Copy<T>>(x: T) {
    let c = coupon_buy::<poly::<(T, T)>::Coupon>();
    coupon_refund(c);
}
fn unused() { poly(1_felt252); }
"#,
    );
    assert_eq!(coupon_poly, "");

    // Polymorphic recursion via `Destruct` (`block_extra_calls`) must stay bounded.
    let destruct_poly = diagnostics_for_virtual_crate(
        &mut db,
        r#"
trait Step<T> { fn step(x: T) nopanic; }
struct W<T> { x: T }
impl WDestruct<T, +Drop<T>, +Copy<T>, impl S: Step<T>> of Destruct<W<T>> {
    fn destruct(self: W<T>) nopanic { let W { x } = self; S::step(x); }
}
impl StepGen<T, +Drop<T>, +Copy<T>> of Step<T> {
    fn step(x: T) nopanic { let _ = W { x: (x, x) }; }
}
fn unused() { let _ = W { x: 1_felt252 }; }
"#,
    );
    assert_eq!(destruct_poly, "");
}
