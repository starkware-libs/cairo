use cairo_lang_compiler::db::RootDatabase;
use cairo_lang_compiler::diagnostics::DiagnosticsReporter;
use cairo_lang_filesystem::cfg::{Cfg, CfgSet};
use cairo_lang_filesystem::db::CrateConfiguration;
use cairo_lang_filesystem::ids::{
    CrateId, Directory, FileKind, FileLongId, SmolStrId, VirtualFile,
};
use cairo_lang_filesystem::set_crate_config;
use cairo_lang_runner::casm_run::format_for_panic;
use cairo_lang_sierra::program::{Program, ProgramArtifact};
use cairo_lang_test_plugin::test_config::TestExpectation;
use cairo_lang_test_plugin::{
    TestCompilationMetadata, TestConfig, TestsCompilationConfig, compile_test_prepared_db,
    test_plugin_suite,
};
use cairo_lang_utils::Intern;
use cairo_lang_utils::byte_array::BYTE_ARRAY_MAGIC;
use itertools::Itertools;
use starknet_types_core::felt::Felt as Felt252;

use crate::{TestCompilation, TestCompiler, TestRunConfig, filter_test_cases, run_tests};

#[test]
fn test_compiled_serialization() {
    use std::path::PathBuf;
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("test_data");

    let compiler = TestCompiler::try_new(
        &path,
        true,
        false,
        TestsCompilationConfig {
            starknet: true,
            add_statements_functions: false,
            add_statements_code_locations: false,
            add_functions_debug_info: false,
            add_type_names: false,
            contract_declarations: None,
            contract_crate_ids: None,
            executable_crate_ids: None,
            replace_ids: false,
        },
    )
    .unwrap();
    let compiled = compiler.build().unwrap();
    let serialized = serde_json::to_string_pretty(&compiled).unwrap();
    let deserialized: TestCompilation<'_> = serde_json::from_str(&serialized).unwrap();

    assert_eq!(compiled.sierra_program, deserialized.sierra_program);
    assert_eq!(compiled.metadata.function_set_costs, deserialized.metadata.function_set_costs);
    assert_eq!(compiled.metadata.named_tests, deserialized.metadata.named_tests);
    assert_eq!(
        compiled.metadata.contracts_info.values().collect_vec(),
        deserialized.metadata.contracts_info.values().collect_vec()
    );
}

#[test]
fn test_format_for_panic() {
    // Valid short string.
    let felts = vec![Felt252::from_hex_unchecked("68656c6c6f")];
    assert_eq!(format_for_panic(felts.into_iter()), "Panicked with 0x68656c6c6f ('hello').");

    // felt252
    let felts = vec![Felt252::from(1)];
    assert_eq!(format_for_panic(felts.into_iter()), "Panicked with 0x1.");

    // Valid string with < 31 characters (no full words).
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        Felt252::from(0), // No full words.
        Felt252::from_hex_unchecked("73686f72742c2062757420737472696e67"), // 'short, but string'
        Felt252::from(17), // pending word length
    ];
    assert_eq!(format_for_panic(felts.into_iter()), "Panicked with \"short, but string\".");

    // Valid string with > 31 characters (with a full word).
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        // A single full word.
        Felt252::from(1),
        // full word: 'This is a long string with more'
        Felt252::from_hex_unchecked(
            "546869732069732061206c6f6e6720737472696e672077697468206d6f7265",
        ),
        // pending word: ' than 31 characters.'
        Felt252::from_hex_unchecked("207468616e20333120636861726163746572732e"),
        // pending word length
        Felt252::from(20),
    ];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with \"This is a long string with more than 31 characters.\"."
    );

    // Only magic.
    let felts = vec![Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC)];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with 0x46a6158a16a947e5916b2a2ca68501a45e93d7110e81aa2d6438b1c57c879a3."
    );

    // num_full_words > usize.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        Felt252::from_hex_unchecked("100000000"),
    ];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with (0x46a6158a16a947e5916b2a2ca68501a45e93d7110e81aa2d6438b1c57c879a3, \
         0x100000000)."
    );

    // Not enough data after num_full_words.
    let felts = vec![Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC), Felt252::from(0)];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with (0x46a6158a16a947e5916b2a2ca68501a45e93d7110e81aa2d6438b1c57c879a3, 0x0 \
         (''))."
    );

    // Not enough full words.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        Felt252::from(1),
        Felt252::from(0),
        Felt252::from(0),
    ];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with (0x46a6158a16a947e5916b2a2ca68501a45e93d7110e81aa2d6438b1c57c879a3, 0x1, \
         0x0 (''), 0x0 (''))."
    );

    // Too much data in full word.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        Felt252::from(1),
        Felt252::from_hex_unchecked(
            "161616161616161616161616161616161616161616161616161616161616161",
        ),
        Felt252::from(0),
        Felt252::from(0),
    ];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with (0x46a6158a16a947e5916b2a2ca68501a45e93d7110e81aa2d6438b1c57c879a3, 0x1, \
         0x161616161616161616161616161616161616161616161616161616161616161, 0x0 (''), 0x0 (''))."
    );

    // num_pending_bytes > usize.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        Felt252::from(0),
        Felt252::from(0),
        Felt252::from_hex_unchecked("100000000"),
    ];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with (0x46a6158a16a947e5916b2a2ca68501a45e93d7110e81aa2d6438b1c57c879a3, 0x0 \
         (''), 0x0 (''), 0x100000000)."
    );

    // "Not enough" data in pending_word (nulls in the beginning).
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        // No full words.
        Felt252::from(0),
        // 'a'
        Felt252::from_hex_unchecked("61"),
        // pending word length. Bigger than the actual data in the pending word.
        Felt252::from(2),
    ];
    assert_eq!(format_for_panic(felts.into_iter()), "Panicked with \"\\0a\".");

    // Too much data in pending_word.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        // No full words.
        Felt252::from(0),
        // 'aa'
        Felt252::from_hex_unchecked("6161"),
        // pending word length. Smaller than the actual data in the pending word.
        Felt252::from(1),
    ];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with (0x46a6158a16a947e5916b2a2ca68501a45e93d7110e81aa2d6438b1c57c879a3, 0x0 \
         (''), 0x6161 ('aa'), 0x1)."
    );

    // Valid string with Null.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        // No full word.
        Felt252::from(0),
        // pending word: 'Hello\0world'
        Felt252::from_hex_unchecked("48656c6c6f00776f726c64"),
        // pending word length
        Felt252::from(11),
    ];
    assert_eq!(format_for_panic(felts.into_iter()), "Panicked with \"Hello\\0world\".");

    // Valid string with a non-printable character.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        // No full word.
        Felt252::from(0),
        // pending word: 'Hello\x11world'
        Felt252::from_hex_unchecked("48656c6c6f11776f726c64"),
        // pending word length
        Felt252::from(11),
    ];
    assert_eq!(format_for_panic(felts.into_iter()), "Panicked with \"Hello\\x11world\".");

    // Valid string with a newline.
    let felts = vec![
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        // No full word.
        Felt252::from(0),
        // pending word: 'Hello\nworld'
        Felt252::from_hex_unchecked("48656c6c6f0a776f726c64"),
        // pending word length
        Felt252::from(11),
    ];
    assert_eq!(format_for_panic(felts.into_iter()), "Panicked with \"Hello\nworld\".");

    // Multiple values: (felt, string, short_string, felt)
    let felts = vec![
        // felt: 0x9999
        Felt252::from(0x9999),
        // String: "hello"
        Felt252::from_hex_unchecked(BYTE_ARRAY_MAGIC),
        Felt252::from(0),
        Felt252::from_hex_unchecked("68656c6c6f"),
        Felt252::from(5),
        // Short string: 'world'
        Felt252::from_hex_unchecked("776f726c64"),
        // felt: 0x8888
        Felt252::from(0x8888),
    ];
    assert_eq!(
        format_for_panic(felts.into_iter()),
        "Panicked with (0x9999, \"hello\", 0x776f726c64 ('world'), 0x8888)."
    );
}

/// Return a named test ([String], [TestConfig]) from a test name and its ignored status.
fn to_named_test(test: &(&str, bool)) -> (String, TestConfig) {
    (
        String::from(test.0),
        TestConfig { available_gas: None, expectation: TestExpectation::Success, ignored: test.1 },
    )
}

/// Return a [TestCompilation] from a list of test names and their ignored status.
fn to_test_compilation<'db>(tests: &[(&str, bool)]) -> TestCompilation<'db> {
    TestCompilation {
        sierra_program: ProgramArtifact::stripped(Program {
            type_declarations: vec![],
            libfunc_declarations: vec![],
            statements: vec![],
            funcs: vec![],
        }),
        metadata: TestCompilationMetadata {
            named_tests: tests.iter().map(to_named_test).collect(),
            contracts_info: Default::default(),
            function_set_costs: Default::default(),
            statements_locations: None,
        },
    }
}

#[test]
fn test_filter_test_cases() {
    assert_eq!(
        filter_test_cases(
            to_test_compilation(&[("test1", false), ("test2", true), ("test3", false)]),
            false,
            false,
            "test"
        ),
        (to_test_compilation(&[("test1", false), ("test2", true), ("test3", false)]), 0)
    );
}

#[test]
fn test_filter_test_cases_include_ignored() {
    assert_eq!(
        filter_test_cases(
            to_test_compilation(&[("test1", false), ("test2", true), ("test3", false)]),
            true,
            false,
            "test"
        ),
        (to_test_compilation(&[("test1", false), ("test2", false), ("test3", false)]), 0)
    );
}

#[test]
fn test_filter_test_cases_ignored() {
    assert_eq!(
        filter_test_cases(
            to_test_compilation(&[("test1", false), ("test2", true), ("test3", false)]),
            false,
            true,
            "test"
        ),
        (to_test_compilation(&[("test2", false)]), 2)
    );
}

#[test]
fn test_filter_test_cases_include_ignored_and_ignored() {
    assert_eq!(
        filter_test_cases(
            to_test_compilation(&[("test1", false), ("test2", true), ("test3", false)]),
            true,
            true,
            "test"
        ),
        (to_test_compilation(&[("test1", false), ("test2", false), ("test3", false)]), 0)
    );
}

#[test]
fn test_run_tests_by_full_name() {
    use std::path::PathBuf;
    // `foo::a::foo::b::check` ends with `foo::b::check`, the name of the other test.
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("test_data_name_suffix");
    let compiler = TestCompiler::try_new(
        &path,
        false,
        true,
        TestsCompilationConfig {
            starknet: false,
            add_statements_functions: false,
            add_statements_code_locations: false,
            add_functions_debug_info: false,
            add_type_names: false,
            contract_declarations: None,
            contract_crate_ids: None,
            executable_crate_ids: None,
            replace_ids: false,
        },
    )
    .unwrap();
    let config = TestRunConfig {
        filter: String::new(),
        include_ignored: false,
        ignored: false,
        profiler_config: None,
        gas_enabled: true,
        print_resource_usage: false,
    };
    let summary = run_tests(None, compiler.build().unwrap(), &config, None).unwrap();
    assert_eq!(summary.passed, ["foo::a::foo::b::check"]);
    assert_eq!(summary.failed, ["foo::b::check"]);
}

#[test]
fn test_invalid_string_in_expected_panic() {
    use std::path::PathBuf;
    // The `expected` strings are not valid string literals (non-ASCII, bad escape).
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("test_data_invalid_expected_panic");
    let compiler = TestCompiler::try_new(
        &path,
        false,
        true,
        TestsCompilationConfig {
            starknet: false,
            add_statements_functions: false,
            add_statements_code_locations: false,
            add_functions_debug_info: false,
            add_type_names: false,
            contract_declarations: None,
            contract_crate_ids: None,
            executable_crate_ids: None,
            replace_ids: false,
        },
    )
    .unwrap();
    let mut diagnostics = String::new();
    let result = DiagnosticsReporter::write_to_string(&mut diagnostics)
        .with_crates(&compiler.main_crate_ids)
        .ensure(&compiler.db);
    assert!(result.is_err());
    assert!(
        diagnostics.contains("String literals can only include ASCII characters."),
        "{diagnostics}"
    );
    assert!(diagnostics.contains("Expected panic must be of the form"), "{diagnostics}");
}

#[test]
fn test_unused_polymorphic_recursion_does_not_overflow() {
    let setup_test_db = |code: &str| {
        let mut db = RootDatabase::builder()
            .detect_corelib()
            .with_cfg(CfgSet::from_iter([Cfg::name("test"), Cfg::kv("target", "test")]))
            .with_default_plugin_suite(test_plugin_suite())
            .build()
            .unwrap();
        let db_ref = &mut db;
        let crate_id = CrateId::plain(db_ref, SmolStrId::from(db_ref, "test_crate"));
        let root = Directory::Virtual {
            files: [(
                "lib.cairo".into(),
                FileLongId::Virtual(VirtualFile {
                    parent: None,
                    name: SmolStrId::from(db_ref, "lib.cairo"),
                    content: SmolStrId::from(db_ref, code),
                    code_mappings: [].into(),
                    kind: FileKind::Module,
                    original_item_removed: false,
                })
                .intern(db_ref),
            )]
            .into(),
            dirs: Default::default(),
        };
        set_crate_config!(db_ref, crate_id, Some(CrateConfiguration::default_for_root(root)));
        let crate_id = CrateId::plain(&db, SmolStrId::from(&db, "test_crate"));
        let crate_input = crate_id.long(&db).clone().into_crate_input(&db);
        (db, crate_input)
    };

    let config = TestsCompilationConfig {
        starknet: false,
        add_statements_functions: false,
        add_statements_code_locations: false,
        add_functions_debug_info: false,
        add_type_names: false,
        contract_declarations: None,
        contract_crate_ids: None,
        executable_crate_ids: None,
        replace_ids: false,
    };

    // Uncompiled polymorphic recursion must not be concretized or overflow the stack.
    let (db, crate_input) = setup_test_db(
        r#"
fn blowup<T, +Drop<T>, +Copy<T>>(x: T) { blowup((x, x)); }
fn unused() { blowup(1_felt252); }
#[test]
fn t() { assert!(1 == 1); }
"#,
    );
    let compiled = compile_test_prepared_db(
        &db,
        config.clone(),
        vec![crate_input.clone()],
        DiagnosticsReporter::stderr().with_crates(&[crate_input]),
    )
    .unwrap();
    let summary = run_tests(
        Some(&db),
        compiled,
        &TestRunConfig {
            filter: String::new(),
            include_ignored: false,
            ignored: false,
            profiler_config: None,
            gas_enabled: true,
            print_resource_usage: false,
        },
        None,
    )
    .unwrap();
    assert_eq!(summary.passed, vec!["test_crate::t"]);
    assert!(summary.failed.is_empty());

    // A compiled test reaching a concrete cycle still reports E3002 while ignoring `unused`.
    let (db, crate_input) = setup_test_db(
        r#"
fn blowup<T, +Drop<T>, +Copy<T>>(x: T) { blowup((x, x)); }
fn unused() { blowup(1_felt252); }
struct S {}
trait A<T> {
    fn f(x: T) -> S { Self::g(x) }
    fn g(x: T) -> S;
}
impl AGen<T> of A<T> {
    fn g(x: T) -> S { Self::f(x) }
}
#[test]
fn t() { let S {} = AGen::<S>::f(S {}); }
"#,
    );
    let mut diagnostics = String::new();
    let result = compile_test_prepared_db(
        &db,
        config,
        vec![crate_input.clone()],
        DiagnosticsReporter::write_to_string(&mut diagnostics).with_crates(&[crate_input]),
    );
    assert!(result.is_err());
    assert_eq!(
        diagnostics.matches("error[E3002]: Variable not dropped.").count(),
        2,
        "{diagnostics}"
    );
}
