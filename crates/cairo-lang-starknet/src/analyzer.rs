use cairo_lang_defs::ids::{
    EnumId, LanguageElementId, ModuleId, ModuleItemId, NamedLanguageElementId, StructId,
};
use cairo_lang_defs::plugin::PluginDiagnostic;
use cairo_lang_filesystem::ids::{DbJoin, SmolStrId};
use cairo_lang_semantic::helper::ModuleHelper;
use cairo_lang_semantic::items::attribute::SemanticQueryAttrs;
use cairo_lang_semantic::items::enm::EnumSemantic;
use cairo_lang_semantic::items::imp::{ImplLookupContext, ImplSemantic};
use cairo_lang_semantic::items::module::ModuleSemantic;
use cairo_lang_semantic::items::structure::{Member, StructSemantic};
use cairo_lang_semantic::plugin::AnalyzerPlugin;
use cairo_lang_semantic::resolve::ResolvedGenericItem;
use cairo_lang_semantic::types::get_impl_at_context;
use cairo_lang_semantic::{
    ConcreteTraitId, ConcreteTraitLongId, ConcreteTypeId, GenericArgumentId, TypeId, TypeLongId,
};
use cairo_lang_syntax::attribute::consts::{ALLOW_ATTR, PHANTOM_ATTR};
use cairo_lang_syntax::node::helpers::QueryAttrs;
use cairo_lang_syntax::node::ids::SyntaxStablePtrId;
use cairo_lang_syntax::node::{TypedStablePtr, TypedSyntaxNode};
use cairo_lang_utils::Intern;
use cairo_lang_utils::ordered_hash_map::OrderedHashMap;
use salsa::Database;

use crate::abi::{ABIError, AbiBuilder, BuilderConfig};
use crate::contract::module_contract;
use crate::plugin::consts::{
    COMPONENT_ATTR, CONTRACT_ATTR, EMBEDDABLE_ATTR, INTERFACE_ATTR, STORAGE_ATTR,
    STORAGE_NODE_ATTR, STORAGE_STRUCT_NAME, STORE_TRAIT,
};
use crate::plugin::storage_interfaces::{StorageMemberKind, get_member_storage_config};
use crate::plugin::utils::has_derive;

const ALLOW_NO_DEFAULT_VARIANT_ATTR: &str = "starknet::store_no_default_variant";
const ALLOW_COLLIDING_PATHS_ATTR: &str = "starknet::colliding_storage_paths";
const ALLOW_INVALID_STORAGE_MEMBERS_ATTR: &str = "starknet::invalid_storage_member_types";

/// Plugin to add diagnostics for contracts for bad ABI generation.
#[derive(Default, Debug)]
pub struct ABIAnalyzer;

impl AnalyzerPlugin for ABIAnalyzer {
    fn diagnostics<'db>(
        &self,
        db: &'db dyn Database,
        module_id: ModuleId<'db>,
    ) -> Vec<PluginDiagnostic<'db>> {
        let mut diagnostics = vec![];
        add_non_starknet_interface_embeddable_diagnostics(db, module_id, &mut diagnostics);
        add_abi_diagnostics(db, module_id, &mut diagnostics);
        diagnostics
    }
}

/// Adds diagnostics for embeddable impls that do not implement a Starknet interface.
fn add_non_starknet_interface_embeddable_diagnostics<'db>(
    db: &'db dyn Database,
    module_id: ModuleId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Ok(module_data) = module_id.module_data(db) else {
        return;
    };
    for (id, item) in module_data.impls(db).iter() {
        if !item.has_attr(db, EMBEDDABLE_ATTR) {
            continue;
        }
        let Ok(impl_trait) = db.impl_def_trait(*id) else { continue };
        if !impl_trait.has_attr(db, INTERFACE_ATTR).unwrap_or(true) {
            diagnostics.push(PluginDiagnostic::warning(
                item.stable_ptr(db).untyped(),
                "Impls with the embeddable attribute must implement a starknet interface trait."
                    .to_string(),
            ));
        }
    }
}

/// Adds diagnostics for ABI generation.
fn add_abi_diagnostics<'db>(
    db: &'db dyn Database,
    module_id: ModuleId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Some(contract) = module_contract(db, module_id) else {
        return;
    };
    let Ok(abi_builder) = AbiBuilder::from_submodule(
        db,
        contract.submodule_id,
        BuilderConfig { account_contract_validations: true },
    ) else {
        return;
    };
    for err in abi_builder.errors() {
        if !matches!(err, ABIError::SemanticError) {
            let location = err.location(db).unwrap_or_else(|| {
                if let Ok(Some(attr)) = contract.module_id().find_attr(db, CONTRACT_ATTR) {
                    attr.stable_ptr.untyped()
                } else {
                    contract.submodule_id.stable_ptr(db).untyped()
                }
            });

            diagnostics.push(PluginDiagnostic::warning(
                location,
                format!("Failed to generate ABI: {err}"),
            ));
        }
    }
}

/// Plugin to add diagnostics for contracts with multiple paths to the same location in storage.
#[derive(Default, Debug)]
pub struct StorageAnalyzer;

impl AnalyzerPlugin for StorageAnalyzer {
    fn diagnostics<'db>(
        &self,
        db: &'db dyn Database,
        module_id: ModuleId<'db>,
    ) -> Vec<PluginDiagnostic<'db>> {
        let mut diagnostics = vec![];
        if let Ok(module_data) = module_id.module_data(db) {
            // Analyze all the structs in the module.
            for id in module_data.structs(db).keys() {
                // Only run the analysis on storage structs or structs with the storage attribute.
                if is_storage_struct(db, *id) {
                    analyze_storage_struct(db, *id, &mut diagnostics);
                }
            }
            // Analyze all the enums in the module.
            for (id, item) in module_data.enums(db).iter() {
                if has_derive(item, db, STORE_TRAIT).is_some()
                    && !item.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_NO_DEFAULT_VARIANT_ATTR)
                {
                    add_derive_store_enum_diags(db, *id, &mut diagnostics);
                }
            }
        }
        diagnostics
    }

    fn declared_allows(&self) -> Vec<String> {
        vec![
            ALLOW_NO_DEFAULT_VARIANT_ATTR.to_string(),
            ALLOW_COLLIDING_PATHS_ATTR.to_string(),
            ALLOW_INVALID_STORAGE_MEMBERS_ATTR.to_string(),
        ]
    }
}

/// Returns whether the struct is a storage node, or the storage struct of a contract or a
/// component.
fn is_storage_struct<'db>(db: &'db dyn Database, struct_id: StructId<'db>) -> bool {
    let module_id = struct_id.parent_module(db);
    struct_id.has_attr(db, STORAGE_NODE_ATTR) == Ok(true)
        || struct_id.has_attr(db, STORAGE_ATTR) == Ok(true)
        || (struct_id.name(db).long(db) == STORAGE_STRUCT_NAME
            && (module_id.has_attr(db, CONTRACT_ATTR).unwrap_or_default()
                || module_id.has_attr(db, COMPONENT_ATTR).unwrap_or_default()))
}

/// Analyzes a storage struct:
/// - Ensures all members implement `ValidStorageTypeTrait`.
/// - Checks for multiple paths to the same location in storage.
fn analyze_storage_struct<'db>(
    db: &'db dyn Database,
    struct_id: StructId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Ok(members) = db.struct_members(struct_id) else {
        return;
    };
    let allow_invalid_members =
        struct_id.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_INVALID_STORAGE_MEMBERS_ATTR) == Ok(true);
    let allow_collisions =
        struct_id.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_COLLIDING_PATHS_ATTR) == Ok(true);

    let lookup_context = ImplLookupContext::new(
        struct_id.parent_module(db),
        match db.struct_generic_params(struct_id) {
            Ok(params) => params.iter().map(|p| p.id()).collect(),
            Err(_) => return,
        },
        db,
    )
    .intern(db);
    let paths_data = &mut StorageStructMembers::default();

    for (member_name, member) in members.iter() {
        let member_ast = member.id.stable_ptr(db).lookup(db);
        let member_allows_invalid =
            member_ast.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_INVALID_STORAGE_MEMBERS_ATTR);

        if !(allow_invalid_members || member_allows_invalid) {
            let concrete_trait_id = concrete_valid_storage_trait(db, member.ty);
            let inference_result = get_impl_at_context(db, lookup_context, concrete_trait_id, None);

            if let Err(inference_error) = inference_result {
                let type_pointer = member_ast.type_clause(db).ty(db);
                diagnostics.push(PluginDiagnostic::warning(
                    type_pointer.stable_ptr(db),
                    format!(
                        "Missing `ValidStorageTypeTrait` for member type. Inference failed with: \
                         `{}`. Possible solutions: implement `Store`, mark type with \
                         `#[storage_node]`, or use valid args for `Vec` or `Map` library types. \
                         To suppress this warning, use \
                         `#[allow(starknet::invalid_storage_member_types)]`.",
                        inference_error.format(db, struct_id.parent_module(db))
                    ),
                ));
            }
        }

        // Check for storage path collisions.
        if allow_collisions
            || member_ast.has_attr_with_arg(db, ALLOW_ATTR, ALLOW_COLLIDING_PATHS_ATTR)
        {
            continue;
        }

        member_analyze(
            db,
            member,
            *member_name,
            paths_data,
            &mut vec![],
            member_ast.name(db).stable_ptr(db).untyped(),
            diagnostics,
        );
    }
}

/// A location in the address space of an analyzed storage struct.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum StorageSlot<'db> {
    /// The address of the struct itself, used by flat values.
    Base,
    /// The address derived from a member name.
    Named(SmolStrId<'db>),
    /// The entries of a flat `Map`, derived directly from its keys.
    MapEntries,
    /// The length of a flat `Vec`, at the address of the struct itself, and its entries, derived
    /// directly from their `u64` indices.
    VecEntries,
}

impl StorageSlot<'_> {
    /// Returns whether the slot is of a flat collection.
    fn is_collection(&self) -> bool {
        matches!(self, Self::MapEntries | Self::VecEntries)
    }

    /// Returns whether the two slots may share an address.
    fn collides_with(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Base, Self::MapEntries) | (Self::MapEntries, Self::Base) => false,
            // A `u64` index is never the hash of a member name.
            (Self::Named(_), Self::VecEntries) | (Self::VecEntries, Self::Named(_)) => false,
            _ => self == other || self.is_collection() || other.is_collection(),
        }
    }
}

/// Helper for the storage analyzer.
#[derive(Default)]
struct StorageStructMembers<'db> {
    /// Maps the slot in actual storage to the path in actual user code.
    slot_to_paths: OrderedHashMap<StorageSlot<'db>, Vec<SmolStrId<'db>>>,
    /// The flat collections, by their path in actual user code.
    collections: Vec<(StorageSlot<'db>, Vec<SmolStrId<'db>>)>,
}

impl<'db> StorageStructMembers<'db> {
    fn handle(
        &mut self,
        db: &'db dyn Database,
        slot: StorageSlot<'db>,
        path_to_member: Vec<SmolStrId<'db>>,
        pointer_to_code: SyntaxStablePtrId<'db>,
        diagnostics: &mut Vec<PluginDiagnostic<'db>>,
    ) {
        let existing_path = if slot.is_collection() {
            self.collections.first().map(|(_, path)| path).or_else(|| {
                self.slot_to_paths
                    .iter()
                    .find(|(other, _)| slot.collides_with(other))
                    .map(|(_, path)| path)
            })
        } else {
            self.slot_to_paths.get(&slot).or_else(|| {
                self.collections
                    .iter()
                    .find(|(other, _)| slot.collides_with(other))
                    .map(|(_, path)| path)
            })
        };
        if let Some(existing_path) = existing_path {
            diagnostics.push(PluginDiagnostic::warning(
                pointer_to_code,
                format!(
                    "The path `{}` collides with existing path `{}`. Fix or add \
                     `#[allow({ALLOW_COLLIDING_PATHS_ATTR})]` if intentional.",
                    path_to_member.join(db, "."),
                    existing_path.join(db, ".")
                ),
            ));
        }
        if slot.is_collection() {
            self.collections.push((slot, path_to_member));
        } else if !self.slot_to_paths.contains_key(&slot) {
            self.slot_to_paths.insert(slot, path_to_member);
        }
    }
}

/// This function is called recursively to analyze all the members of a struct.
/// For every member, it checks if it has the `flat` attribute. If it does, it
/// recursively analyzes all the members of the struct that the member points to.
/// Otherwise, it adds the path to the `StorageStructMembers` struct.
/// For example, if the path is:
/// member1.member2.member3
/// where member1 is flat with a member member2 which is flat and a member member3 which is not
/// flat, The function will iterate until it reaches member3 and add the path
/// member1.member2.member3 to the `StorageStructMembers` struct.
fn member_analyze<'db>(
    db: &'db dyn Database,
    member: &Member<'db>,
    member_name: SmolStrId<'db>,
    paths_data: &mut StorageStructMembers<'db>,
    user_data_path: &mut Vec<SmolStrId<'db>>,
    pointer_to_code: SyntaxStablePtrId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    user_data_path.push(member_name);
    let member_ast = member.id.stable_ptr(db).lookup(db);
    // Ignoring diagnostics as these would have been reported previously.
    let config = get_member_storage_config(db, &member_ast, &mut vec![]);
    if config.kind == StorageMemberKind::Basic {
        let name = config.rename.map(|rename| SmolStrId::from(db, rename)).unwrap_or(member_name);
        paths_data.handle(
            db,
            StorageSlot::Named(name),
            user_data_path.clone(),
            pointer_to_code,
            diagnostics,
        );
        user_data_path.pop();
        return;
    }
    let member_struct = match member.ty.long(db) {
        TypeLongId::Concrete(ConcreteTypeId::Struct(member_struct)) => Some(*member_struct),
        _ => None,
    };
    let Some(member_struct) = member_struct.filter(|id| {
        config.kind == StorageMemberKind::SubStorage || is_storage_struct(db, id.struct_id(db))
    }) else {
        let slot = if config.kind != StorageMemberKind::Flat {
            StorageSlot::Named(member_name)
        } else if let Some(member_struct) = member_struct
            && member_struct.struct_id(db).has_attr(db, PHANTOM_ATTR) == Ok(true)
        {
            if member_struct.struct_id(db) == storage_vec_struct(db) {
                StorageSlot::VecEntries
            } else {
                StorageSlot::MapEntries
            }
        } else {
            StorageSlot::Base
        };
        paths_data.handle(db, slot, user_data_path.clone(), pointer_to_code, diagnostics);
        user_data_path.pop();
        return;
    };
    for (inner_member_name, inner_member) in
        db.concrete_struct_members(member_struct).unwrap().iter()
    {
        member_analyze(
            db,
            inner_member,
            *inner_member_name,
            paths_data,
            user_data_path,
            pointer_to_code,
            diagnostics,
        );
    }
    user_data_path.pop();
}

/// Adds diagnostics for an enum deriving `starknet::Store`.
///
/// Specifically finds cases missing a `#[default]` variant.
fn add_derive_store_enum_diags<'db>(
    db: &'db dyn Database,
    id: EnumId<'db>,
    diagnostics: &mut Vec<PluginDiagnostic<'db>>,
) {
    let Ok(variants) = db.enum_variants(id) else { return };
    if !variants
        .iter()
        .any(|(_, variant_id)| variant_id.stable_ptr(db).lookup(db).has_attr(db, "default"))
    {
        diagnostics.push(PluginDiagnostic::warning(
            id.stable_ptr(db).untyped(),
            format!(
                "Enum with `#[derive({STORE_TRAIT})] has no default variant. Either add one, or \
                 add `#[allow({ALLOW_NO_DEFAULT_VARIANT_ATTR})]`"
            ),
        ));
    }
}

/// Returns the `starknet::storage::Vec` struct.
fn storage_vec_struct<'db>(db: &'db dyn Database) -> StructId<'db> {
    let module_id =
        ModuleHelper::core(db).submodule("starknet").submodule("storage").submodule("vec").id;
    let name = "Vec";
    let Ok(Some(ModuleItemId::Struct(struct_id))) =
        db.module_item_by_name(module_id, SmolStrId::from(db, name))
    else {
        panic!("`{name}` not found in `{}`.", module_id.full_path(db));
    };
    struct_id
}

/// Resolves the concrete `ValidStorageTypeTrait` for a given type.
fn concrete_valid_storage_trait<'db>(
    db: &'db dyn Database,
    ty: TypeId<'db>,
) -> ConcreteTraitId<'db> {
    let module_id = ModuleHelper::core(db).submodule("starknet").submodule("storage").id;
    let name = "ValidStorageTypeTrait";
    let Some(ResolvedGenericItem::Trait(trait_id)) = db
        .module_item_by_name(module_id, SmolStrId::from(db, name))
        .ok()
        .flatten()
        .and_then(|item| ResolvedGenericItem::from_module_item(db, item).ok())
    else {
        panic!("`{name}` not found in `{}`.", module_id.full_path(db));
    };
    ConcreteTraitLongId { trait_id, generic_args: vec![GenericArgumentId::Type(ty)] }.intern(db)
}
