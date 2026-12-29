use cairo_lang_test_utils::test;
use indoc::indoc;
use test_case::test_case;

use crate::ProgramParser;
use crate::extensions::core::{CoreLibfunc, CoreType};
use crate::extensions::{ExtensionError, SpecializationError};
use crate::program::{
    ConcreteLibfuncLongId, ConcreteTypeLongId, GenericArg, LibfuncDeclaration, TypeDeclaration,
};
use crate::program_registry::{ProgramRegistry, ProgramRegistryError};

#[test]
fn basic_insertion() {
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new()
                .parse(indoc! {"
                    type u128 = u128;
                    type GasBuiltin = GasBuiltin;
                    type NonZeroInt = NonZero<u128>;

                    libfunc rename_u128 = rename<u128>;
                    libfunc rename_gb = rename<GasBuiltin>;

                    return();
                    return();

                    Func1@0(a: u128, gb: GasBuiltin) -> (GasBuiltin);
                    Func2@1() -> ();
                "})
                .unwrap()
        )
        .map(|_| ()),
        Ok(())
    );
}

#[test_case(
    indoc! {"
        type C = Const<B, 3>;
        type B = BoundedInt<10, 0> [storable: true, drop: true, dup: true, zero_sized: false];
    "},
    "C",
    "Const";
    "const of inverted bounded int"
)]
#[test_case(
    indoc! {"
        type R = IntRange<T>;
        type T = u8 [storable: true, drop: false, dup: true, zero_sized: false];
    "},
    "R",
    "IntRange";
    "int range of wrongly declared u8"
)]
#[test_case(
    indoc! {"
        type In = CircuitInput<0>;
        type Outputs = Struct<ut@Tuple, G>;
        type C = Circuit<Outputs>;
        type G = AddModGate<In> [storable: false, drop: false, dup: false, zero_sized: true];
    "},
    "C",
    "Circuit";
    "circuit with gate missing an input"
)]
#[test_case(
    indoc! {"
        type In = CircuitInput<0>;
        type Outputs = Struct<ut@Tuple, G>;
        type C = Circuit<Outputs>;
        type G = AddModGate<In, In, In> [storable: false, drop: false, dup: false, zero_sized: true];
    "},
    "C",
    "Circuit";
    "circuit with gate with extra input"
)]
#[test_case(
    indoc! {"
        type In = CircuitInput<0>;
        type Outputs = Struct<ut@Tuple, G>;
        type C = Circuit<Outputs>;
        type G = AddModGate<In, 5> [storable: false, drop: false, dup: false, zero_sized: true];
    "},
    "C",
    "Circuit";
    "circuit with gate with value input"
)]
#[test_case(
    indoc! {"
        type Outputs = Struct<ut@Tuple, G>;
        type C = Circuit<Outputs>;
        type G = AddModGate<In0, In1> [storable: false, drop: false, dup: false, zero_sized: true];
        type In0 = CircuitInput<0> [storable: false, drop: false, dup: false, zero_sized: true];
        type In1 = CircuitInput<0> [storable: false, drop: false, dup: false, zero_sized: true];
    "},
    "C",
    "Circuit";
    "circuit with duplicate input index"
)]
fn invalid_forward_declared_type(program: &str, concrete_id: &str, type_id: &str) {
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new().parse(program).unwrap()
        )
        .map(|_| ()),
        Err(Box::new(ProgramRegistryError::TypeSpecialization {
            concrete_id: concrete_id.into(),
            error: ExtensionError::TypeSpecialization {
                type_id: type_id.into(),
                error: SpecializationError::UnsupportedGenericArg,
            },
        }))
    );
}

#[test]
fn function_id_double_declaration() {
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new()
                .parse(indoc! {"
                    used_id@1(a: int, gb: GasBuiltin) -> (GasBuiltin);
                    used_id@6() -> ();
                "})
                .unwrap()
        )
        .map(|_| ()),
        Err(Box::new(ProgramRegistryError::FunctionIdAlreadyExists("used_id".into())))
    );
}

#[test]
fn type_id_double_declaration() {
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new()
                .parse(indoc! {"
                    type used_id = u128;
                    type used_id = GasBuiltin;
                    "})
                .unwrap()
        )
        .map(|_| ()),
        Err(Box::new(ProgramRegistryError::TypeConcreteIdAlreadyExists("used_id".into())))
    );
}

#[test]
fn concrete_type_double_declaration() {
    let long_id = ConcreteTypeLongId { generic_id: "u128".into(), generic_args: vec![] };
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new()
                .parse(indoc! {"
                    type int1 = u128;
                    type int2 = u128;
                "})
                .unwrap()
        )
        .map(|_| ()),
        Err(Box::new(ProgramRegistryError::TypeAlreadyDeclared(Box::new(TypeDeclaration {
            id: "int2".into(),
            long_id,
            declared_type_info: None
        }))))
    );
}

#[test]
fn libfunc_id_double_declaration() {
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new()
                .parse(indoc! {"
                    type u128 = u128;
                    type GasBuiltin = GasBuiltin;
                    libfunc used_id = rename<u128>;
                    libfunc used_id = rename<GasBuiltin>;
                "})
                .unwrap()
        )
        .map(|_| ()),
        Err(Box::new(ProgramRegistryError::LibfuncConcreteIdAlreadyExists("used_id".into())))
    );
}

#[test]
fn concrete_libfunc_double_declaration() {
    let long_id = ConcreteLibfuncLongId {
        generic_id: "rename".into(),
        generic_args: vec![GenericArg::Type("u128".into())],
    };
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new()
                .parse(indoc! {"
                    type u128 = u128;
                    libfunc rename1 = rename<u128>;
                    libfunc rename2 = rename<u128>;
                "})
                .unwrap()
        )
        .map(|_| ()),
        Err(Box::new(ProgramRegistryError::LibfuncAlreadyDeclared(Box::new(LibfuncDeclaration {
            id: "rename2".into(),
            long_id,
        }))))
    );
}

#[test]
fn circuit_with_cyclic_gates() {
    assert_eq!(
        ProgramRegistry::<CoreType, CoreLibfunc>::new(
            &ProgramParser::new()
                .parse(indoc! {"
                    type In = CircuitInput<0>;
                    type Gate0 = AddModGate<Gate1, In>;
                    type Gate1 = AddModGate<Gate0, In> \
                        [storable: false, drop: false, dup: false, zero_sized: true];
                    type Outputs = Struct<ut@Tuple, Gate0>;
                    type C = Circuit<Outputs>;
                "})
                .unwrap()
        )
        .map(|_| ()),
        Err(Box::new(ProgramRegistryError::TypeSpecialization {
            concrete_id: "C".into(),
            error: ExtensionError::TypeSpecialization {
                type_id: "Circuit".into(),
                error: SpecializationError::UnsupportedGenericArg,
            },
        }))
    );
}
