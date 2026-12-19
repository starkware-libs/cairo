use cairo_lang_filesystem::ids::{
    FileId, FileKind, FileLongId, SmolStrId, SpanInFile, VirtualFile,
};
use cairo_lang_filesystem::span::{TextOffset, TextSpan, TextWidth};
use cairo_lang_filesystem::test_utils::FilesDatabaseForTesting;
use cairo_lang_test_utils::test;
use cairo_lang_utils::Intern;
use indoc::indoc;
use salsa::Database;

use super::{DiagnosticEntry, DiagnosticsBuilder};

// Test diagnostic.
#[derive(Clone, Debug, Eq, Hash, PartialEq, salsa::SalsaValue)]
struct SimpleDiag<'db> {
    file_id: FileId<'db>,
}
impl<'db> DiagnosticEntry<'db> for SimpleDiag<'db> {
    fn format(&self, _db: &dyn Database) -> String {
        "Simple diagnostic.".into()
    }

    fn location(&self, _db: &'db dyn Database) -> SpanInFile<'db> {
        SpanInFile {
            file_id: self.file_id,
            span: TextSpan::new(TextOffset::START, TextWidth::new_for_testing(6).as_offset()),
        }
    }

    fn is_same_kind(&self, _other: &Self) -> bool {
        true
    }
}

fn setup<'db>(db: &'db FilesDatabaseForTesting) -> FileId<'db> {
    FileLongId::Virtual(VirtualFile {
        parent: None,
        name: SmolStrId::from(db, "dummy_file.sierra"),
        content: SmolStrId::from(db, "abcd\nefg.\n"),
        code_mappings: [].into(),
        kind: FileKind::Module,
        original_item_removed: false,
    })
    .intern(db)
}

#[test]
fn test_diagnostics() {
    let db_val = FilesDatabaseForTesting::default();
    let file_id = setup(&db_val);

    let mut diagnostics: DiagnosticsBuilder<'_, SimpleDiag<'_>> = DiagnosticsBuilder::default();
    let diagnostic = SimpleDiag { file_id };
    diagnostics.add(diagnostic);

    assert_eq!(
        diagnostics.build().format(&db_val),
        indoc! { "
            error: Simple diagnostic.
             --> dummy_file.sierra:1:1-2:1
              abcd
             _^
            | efg.
            |_^

        " }
    );
}


#[test]
fn test_get_diagnostics_without_duplicates_different_files_same_span() {
    let db_val = FilesDatabaseForTesting::default();
    let file_a = FileLongId::Virtual(VirtualFile {
        parent: None,
        name: SmolStrId::from(&db_val, "file_a.sierra"),
        content: SmolStrId::from(&db_val, "abcd\nefg.\n"),
        code_mappings: [].into(),
        kind: FileKind::Module,
        original_item_removed: false,
    })
    .intern(&db_val);
    let file_b = FileLongId::Virtual(VirtualFile {
        parent: None,
        name: SmolStrId::from(&db_val, "file_b.sierra"),
        content: SmolStrId::from(&db_val, "abcd\nefg.\n"),
        code_mappings: [].into(),
        kind: FileKind::Module,
        original_item_removed: false,
    })
    .intern(&db_val);

    let mut diagnostics: DiagnosticsBuilder<'_, SimpleDiag<'_>> = DiagnosticsBuilder::default();
    diagnostics.add(SimpleDiag { file_id: file_a });
    diagnostics.add(SimpleDiag { file_id: file_a });
    diagnostics.add(SimpleDiag { file_id: file_b });

    let deduped = diagnostics.build().get_diagnostics_without_duplicates(&db_val);
    assert_eq!(deduped, vec![SimpleDiag { file_id: file_a }, SimpleDiag { file_id: file_b }]);
}
