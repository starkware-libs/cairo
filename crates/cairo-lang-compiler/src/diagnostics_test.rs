use cairo_lang_filesystem::db::CrateConfiguration;
use cairo_lang_filesystem::ids::{
    CrateId, Directory, FileKind, FileLongId, SmolStrId, VirtualFile,
};
use cairo_lang_filesystem::set_crate_config;
use cairo_lang_utils::Intern;

use crate::db::RootDatabase;
use crate::diagnostics::{DiagnosticsReporter, get_diagnostics_as_string};
use crate::{CompilerConfig, compile_prepared_db};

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
    set_crate_config!(db, crate_id, Some(CrateConfiguration::default_for_root(root)));
    let crate_id = CrateId::plain(db, SmolStrId::from(db, "test_crate"));
    let crate_input = crate_id.long(db).clone().into_crate_input(db);
    let mut diagnostics = String::new();
    let _ = compile_prepared_db(
        db,
        vec![crate_id],
        CompilerConfig {
            diagnostics_reporter: DiagnosticsReporter::write_to_string(&mut diagnostics)
                .with_crates(&[crate_input]),
            ..CompilerConfig::default()
        },
    );
    diagnostics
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

    // Diamond call DAG of depth 30 reaching a concrete cycle must finish without exponential
    // blowup or duplicate diagnostics.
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
}
