use std::cmp::Ordering;
use std::fmt;

use cairo_lang_diagnostics::DiagnosticsBuilder;
use cairo_lang_filesystem::db::FilesGroup;
use cairo_lang_filesystem::ids::{FileKind, FileLongId, SmolStrId, VirtualFile};
use cairo_lang_filesystem::span::{TextSpan, TextWidth};
use cairo_lang_parser::ParserDiagnostic;
use cairo_lang_parser::macro_helpers::token_tree_as_wrapped_arg_list;
use cairo_lang_parser::parser::Parser;
use cairo_lang_syntax as syntax;
use cairo_lang_syntax::node::ast::{TokenTreeNode, UsePath};
use cairo_lang_syntax::node::{SyntaxNode, Terminal, TypedSyntaxNode, ast};
use cairo_lang_utils::Intern;
use cairo_lang_utils::ordered_hash_map::OrderedHashMap;
use cairo_lang_utils::smol_str::SmolStr;
use itertools::{Itertools, chain};
use salsa::Database;
use syntax::node::kind::SyntaxKind;

use crate::FormatterConfig;

/// A `use` path endpoint: a name with an optional alias, or the glob `*`.
#[derive(Debug, Clone, PartialEq, Eq)]
struct Leaf {
    name: String,
    alias: Option<String>,
}
impl Ord for Leaf {
    fn cmp(&self, other: &Self) -> Ordering {
        compare_names(&self.name, &other.name).then_with(|| self.alias.cmp(&other.alias))
    }
}
impl PartialOrd for Leaf {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}
impl fmt::Display for Leaf {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.alias {
            Some(alias) => write!(f, "{} as {alias}", self.name),
            None => write!(f, "{}", self.name),
        }
    }
}

/// An owned `use` path, mirroring the shape of `ast::UsePath`.
///
/// Both the paths emitted by the merge tree and the paths of parsed `use` items are ordered
/// through this type, so merging and sorting agree on a single ordering.
#[derive(Debug, Clone)]
enum OwnedUsePath {
    Leaf(Leaf),
    Single { segment: String, rest: Box<OwnedUsePath> },
    Multi(Vec<OwnedUsePath>),
}
impl OwnedUsePath {
    /// Extracts the path from the syntax node, removing any trivia.
    fn from_ast(db: &dyn Database, use_path: &UsePath<'_>) -> Self {
        match use_path {
            UsePath::Leaf(leaf) => Self::Leaf(Leaf {
                name: leaf.extract_ident(db).to_string(),
                alias: leaf.extract_alias(db).map(|alias| alias.to_string()),
            }),
            UsePath::Single(single) => Self::Single {
                segment: single.extract_ident(db).to_string(),
                rest: Box::new(Self::from_ast(db, &single.use_path(db))),
            },
            UsePath::Multi(multi) => Self::Multi(
                multi.use_paths(db).elements(db).map(|path| Self::from_ast(db, &path)).collect(),
            ),
            UsePath::Star(_) => Self::Leaf(Leaf { name: "*".to_string(), alias: None }),
        }
    }
}
impl Ord for OwnedUsePath {
    fn cmp(&self, other: &Self) -> Ordering {
        match (self, other) {
            // Multi vs multi: compare their minimal children.
            (Self::Multi(a), Self::Multi(b)) => a.iter().min().cmp(&b.iter().min()),
            // Multi is always after other types of paths.
            (Self::Multi(_), _) => Ordering::Greater,
            (_, Self::Multi(_)) => Ordering::Less,
            (Self::Leaf(a), Self::Leaf(b)) => a.cmp(b),
            // Leaf is ordered before Single with the same name.
            (Self::Leaf(a), Self::Single { segment: b, .. }) => {
                compare_names(&a.name, b).then(Ordering::Less)
            }
            (Self::Single { segment: a, .. }, Self::Leaf(b)) => {
                compare_names(a, &b.name).then(Ordering::Greater)
            }
            (
                Self::Single { segment: a, rest: a_rest },
                Self::Single { segment: b, rest: b_rest },
            ) => compare_names(a, b).then_with(|| a_rest.cmp(b_rest)),
        }
    }
}
impl PartialOrd for OwnedUsePath {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}
impl PartialEq for OwnedUsePath {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == Ordering::Equal
    }
}
impl Eq for OwnedUsePath {}
impl fmt::Display for OwnedUsePath {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Leaf(leaf) => write!(f, "{leaf}"),
            Self::Single { segment, rest } => write!(f, "{segment}::{rest}"),
            Self::Multi(paths) => write!(f, "{{{}}}", paths.iter().format(", ")),
        }
    }
}

/// Represents a tree structure for organizing and merging `use` statements.
#[derive(Default, Debug)]
struct UseTree {
    /// A map of child nodes, where the key is the segment of the `use` path and the value is
    /// another `UseTree` representing the nested structure.
    children: OrderedHashMap<String, UseTree>,
    /// The `use` path endpoints at this level.
    leaves: Vec<Leaf>,
}

impl UseTree {
    /// Inserts a path into the `UseTree`, creating nested entries as needed.
    fn insert_path(&mut self, use_path: OwnedUsePath) {
        match use_path {
            OwnedUsePath::Leaf(leaf) => self.leaves.push(leaf),
            OwnedUsePath::Single { segment, rest } => {
                self.children.entry(segment).or_default().insert_path(*rest);
            }
            OwnedUsePath::Multi(paths) => {
                for path in paths {
                    self.insert_path(path);
                }
            }
        }
    }

    /// Merge and organize the `use` paths in a hierarchical structure.
    fn create_merged_use_items(mut self, allow_duplicate_uses: bool) -> Vec<OwnedUsePath> {
        let mut nested_paths = vec![];
        for (segment, subtree) in self.children {
            nested_paths.extend(
                subtree.create_merged_use_items(allow_duplicate_uses).into_iter().map(|rest| {
                    OwnedUsePath::Single { segment: segment.clone(), rest: Box::new(rest) }
                }),
            );
        }

        if !allow_duplicate_uses {
            self.leaves.sort();
            self.leaves.dedup();
        }
        let mut leaves = self.leaves.into_iter().map(OwnedUsePath::Leaf);
        if leaves.len() > 1 {
            nested_paths.push(OwnedUsePath::Multi(leaves.collect()));
        } else {
            nested_paths.extend(&mut leaves);
        }

        nested_paths
    }

    /// Making sure `self` imports do not remain by themselves.
    fn organize_self_imports(&mut self) {
        // First canonicalizing existing `self` to a direct module.
        for (segment, child) in self.children.iter_mut() {
            // Calling recursively to make sure all children are organized.
            child.organize_self_imports();
            // If the expected imports are only of `self` pushing them to parent.
            if child.leaves.iter().all(|leaf| leaf.name == "self") {
                for leaf in child.leaves.drain(..) {
                    self.leaves.push(Leaf { name: segment.clone(), alias: leaf.alias });
                }
            }
        }
    }
}

#[derive(Clone, Debug, Copy, PartialEq, Eq, PartialOrd, Ord)]
/// Defines the break point behavior.
/// Defined in get_break_line_point_properties.
pub enum BreakLinePointIndentation {
    /// Represents a break line point group which should be indented when broken. For example,
    /// binary expr:
    ///
    /// let x = 1
    ///     + 2
    ///     + 3
    ///     + 4
    Indented,
    /// Represents a break line point group which should be indented when broken, except for the
    /// last one in the group. For example, the break points before and after a StructArgList
    /// indent the list itself, but the closing braces should not be indented:
    ///
    /// let x = Struct {
    ///     first_arg: first_arg, second_arg: second_arg,
    /// };
    IndentedWithTail,
    /// Represents a break line point which should not be indented when broken. For example, the
    /// break points after TerminalComma of StructArgList.
    /// Notice that the break line points StructArgList wrapping it incur indentation.
    ///
    /// let x = Struct {
    ///     first_arg: first_arg,
    ///     second_arg: second_arg,
    ///     third_arg: third_arg,
    ///     fourth_arg: fourth_arg,
    ///     fifth_arg: fifth_arg,
    /// };
    NotIndented,
}

#[derive(Clone, Debug, PartialEq, Eq)]
/// Properties defining the behavior of a break line point.
pub struct BreakLinePointProperties {
    /// Indicates that the break line point was added instead of an empty line in the code, which
    /// means it must be preserved in the output. Notice that the number of consecutive empty line
    /// break points is limited and not all empty lines in the code create an empty line break
    /// points.
    pub is_empty_line_breakpoint: bool,
    /// Breaking precedence, lower values will break first.
    pub precedence: usize,
    /// Dictates the breaking indentation behavior.
    pub break_indentation: BreakLinePointIndentation,
    /// Indicates whether a breakpoint is optional. An optional breakpoint may be broken only if
    /// the line is too long. A non-optional breakpoint is always broken.
    pub is_optional: bool,
    /// Indicates to put a space instead of the break line point if it were not broken.
    pub space_if_not_broken: bool,
    /// Indicates that in a group of such breakpoints, only one should be broken, specifically the
    /// last one which fits in the line length.
    pub is_single_breakpoint: bool,
    /// Indicates whether a comma should be added when the line breaks.
    pub is_comma_if_broken: bool,
}
impl Ord for BreakLinePointProperties {
    fn cmp(&self, other: &Self) -> Ordering {
        match self.is_empty_line_breakpoint.cmp(&other.is_empty_line_breakpoint) {
            Ordering::Equal => self.precedence.cmp(&other.precedence),
            other => other,
        }
    }
}

impl PartialOrd for BreakLinePointProperties {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl BreakLinePointProperties {
    pub fn new(
        precedence: usize,
        break_indentation: BreakLinePointIndentation,
        is_optional: bool,
        space_if_not_broken: bool,
    ) -> Self {
        Self {
            precedence,
            break_indentation,
            is_optional,
            space_if_not_broken,
            is_empty_line_breakpoint: false,
            is_single_breakpoint: false,
            is_comma_if_broken: false,
        }
    }
    pub fn set_comma_if_broken(&mut self) {
        self.is_comma_if_broken = true;
    }
    pub fn is_comma_if_broken(&self) -> bool {
        self.is_comma_if_broken
    }
    pub fn new_empty_line() -> Self {
        Self {
            precedence: 0,
            break_indentation: BreakLinePointIndentation::NotIndented,
            is_optional: false,
            space_if_not_broken: false,
            is_empty_line_breakpoint: true,
            is_single_breakpoint: false,
            is_comma_if_broken: false,
        }
    }
    pub fn set_single_breakpoint(&mut self) {
        self.is_single_breakpoint = true;
    }
    /// Makes all the breakpoints of the list break together, instead of only one of them.
    pub fn set_line_by_line(&mut self) {
        self.is_single_breakpoint = false;
    }
    pub fn unset_comma_if_broken(&mut self) {
        self.is_comma_if_broken = false;
    }
}

/// The possible parts of line trees.
#[derive(Clone, Debug)]
enum LineComponent {
    /// A simple string to be printed.
    Token(String),
    /// Any break line point inside a protected zone is ignored unless
    /// it has no sibling break line points.
    /// For example, in the expression let "x = 1 * (2 + 3);" everything inside the parentheses
    /// is collected into a protected zone and is broken only if the line is too
    /// long after the first break line point (the one before the '*' operator) is broken.
    /// More generally, any break point inside a protected zone is ignored unless there
    /// are no breakpoints which are direct children of the parent LineBuilder.
    /// The precedence dictates the order of breaking the protected zones, among sibling protected
    /// zones. For example, the body of a function should be broken into separate lines before
    /// the function signature.
    ProtectedZone { builder: LineBuilder, precedence: usize },
    /// Represents a space in the code.
    Space,
    /// Represents a leading indent.
    Indent(usize),
    /// An optional break line point, that will be used if the line is too long.
    BreakLinePoint(BreakLinePointProperties),
    /// A component representing a comment in the code. Leading (not trailing) comments are
    /// disregarded when computing line width as it belongs to another line.
    Comment { content: String, is_trailing: bool },
}
impl LineComponent {
    pub fn width(&self) -> usize {
        match self {
            Self::Token(s) => s.len(),
            Self::ProtectedZone { builder, .. } => builder.width(),
            Self::Space => 1,
            Self::Indent(n) => *n,
            Self::BreakLinePoint(properties) => usize::from(properties.space_if_not_broken),
            Self::Comment { content, is_trailing } => {
                if *is_trailing {
                    content.len()
                } else {
                    // Comments before a line are not accounted for the line width.
                    0
                }
            }
        }
    }
    /// Returns if the component is a trivia component, i.e. does not contain any code.
    fn is_trivia(&self) -> bool {
        matches!(
            self,
            Self::Comment { .. } | Self::Space | Self::Indent(_) | Self::BreakLinePoint(_)
        )
    }
}
impl fmt::Display for LineComponent {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Token(s) => write!(f, "{s}"),
            Self::ProtectedZone { builder, .. } => write!(f, "{builder}"),
            Self::Space => write!(f, " "),
            Self::Indent(n) => write!(f, "{}", " ".repeat(*n)),
            Self::BreakLinePoint(properties) => {
                write!(f, "{}", if properties.space_if_not_broken { " " } else { "" })
            }
            Self::Comment { content, .. } => write!(f, "{content}"),
        }
    }
}

/// Represents a line in the code, separated by optional break line points.
/// Used to break the line if too long.
#[derive(Clone, Debug)]
struct LineBuilder {
    children: Vec<LineComponent>,
    /// Indicates whether this builder is open, which means any new child should
    /// be (recursively) appended to it. Otherwise, new children will be appended as its sibling.
    is_open: bool,
    /// Added break line points are temporarily collected into this vector. The vector is flushed
    /// into the children vector if any other LineComponent is pushed. This prevents break line
    /// points from being added to the end of a line.
    pending_break_line_points: Vec<LineComponent>,
}
impl fmt::Display for LineBuilder {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.is_only_indents() {
            write!(f, "")
        } else {
            write!(f, "{}", self.children.iter().format(""))
        }
    }
}
impl LineBuilder {
    /// Creates a new intermediate line.
    pub fn default() -> Self {
        Self { children: vec![], is_open: true, pending_break_line_points: vec![] }
    }
    /// Creates a new line builder initialized with an indent component.
    pub fn new(indent_size: usize) -> Self {
        if indent_size > 0 {
            Self {
                children: vec![LineComponent::Indent(indent_size)],
                is_open: true,
                pending_break_line_points: vec![],
            }
        } else {
            Self::default()
        }
    }
    /// Adds a sub-builder as the next child.
    /// All subsequent children will be added to this sub builder until set as closed.
    fn open_sub_builder(&mut self, precedence: usize) {
        let active_builder = self.get_active_builder_mut();
        active_builder.flush_pending_break_line_points();
        active_builder.push_child(LineComponent::ProtectedZone {
            builder: LineBuilder::default(),
            precedence,
        });
    }
    /// Sets the last child, which is assumed to be a LineBuilder, as close.
    /// New children will be siblings of this subtree.
    fn close_sub_builder(&mut self) {
        let active_builder = self.get_active_builder_mut();
        active_builder.flush_pending_break_line_points();
        active_builder.is_open = false;
    }
    /// Adds a line component as the next child. If the last child is an open LineBuilder the child
    /// is recursively appended to the sub builder.
    fn push_child(&mut self, component: LineComponent) {
        match &component {
            LineComponent::BreakLinePoint(properties) if !properties.is_empty_line_breakpoint => {
                if !self.is_only_indents() {
                    self.get_active_builder_mut().pending_break_line_points.push(component);
                }
            }
            _ => {
                let active_builder = self.get_active_builder_mut();
                active_builder.flush_pending_break_line_points();
                active_builder.children.push(component);
            }
        }
    }
    /// Appends a string to the line.
    pub fn push_str(&mut self, s: &str) {
        self.push_child(LineComponent::Token(s.to_string()));
    }
    /// Appends a space to the line.
    pub fn push_space(&mut self) {
        self.push_child(LineComponent::Space);
    }
    /// Appends a user-inserted empty line to the line.
    pub fn push_empty_line_break_line_point(&mut self) {
        self.push_child(LineComponent::BreakLinePoint(BreakLinePointProperties::new_empty_line()));
    }
    /// Appends an optional break line point.
    pub fn push_break_line_point(&mut self, properties: BreakLinePointProperties) {
        self.push_child(LineComponent::BreakLinePoint(properties));
    }
    /// Appends a comment to the line.
    pub fn push_comment(&mut self, content: &str, is_trailing: bool) {
        // Aggregate consecutive comment lines into one.
        let active_builder = self.get_active_builder_mut();
        if let Some(LineComponent::Comment { content: prev_content, is_trailing }) =
            active_builder.children.last_mut()
            && !*is_trailing
        {
            *prev_content += "\n";
            *prev_content += content;
            return;
        }
        self.push_child(LineComponent::Comment { content: content.to_string(), is_trailing });
        self.push_break_line_point(BreakLinePointProperties::new(
            // Should be greater than any other precedence.
            usize::MAX,
            BreakLinePointIndentation::NotIndented,
            false,
            false,
        ));
    }
    /// Appends all the pending break line points to the builder. Should be called whenever a
    /// component of another type (i.e. not a break line point) is appended.
    fn flush_pending_break_line_points(&mut self) {
        self.children.append(&mut self.pending_break_line_points);
    }
    /// The width, in number of chars, of the whole LineTree.
    fn width(&self) -> usize {
        self.width_between(0, self.children.len())
    }
    /// The width, in number of chars, between the `start`th (inclusive)
    /// and `end`th (exclusive) children.
    fn width_between(&self, start: usize, end: usize) -> usize {
        // TODO(Gil): Optimize to O(1).
        self.children[start..end].iter().fold(0, |sum, node| sum + node.width())
    }
    /// Returns the next break line point properties from within all the break line points
    /// which are a direct child of this tree, or None if there are no such break line points.
    fn get_next_break_properties(&self) -> Option<BreakLinePointProperties> {
        self.children
            .iter()
            .filter_map(|child| {
                if let LineComponent::BreakLinePoint(properties) = child {
                    Some(properties.clone())
                } else {
                    None
                }
            })
            .min()
    }
    /// Returns a vector of the positions of all the break line point children which have the
    /// specified precedence.
    fn get_break_point_indices_by_precedence(&self, precedence: usize) -> Vec<usize> {
        self.children
            .iter()
            .enumerate()
            .filter_map(|(i, child)| match child {
                LineComponent::BreakLinePoint(properties)
                    if properties.precedence == precedence =>
                {
                    Some(i)
                }
                _ => None,
            })
            .collect()
    }
    /// Recursively calls break_line_tree until no break_line_point or protected zone exists in the
    /// tree. Returns a vec of strings, each one represents a line.
    fn break_line_tree(&self, max_line_width: usize, tab_size: usize) -> Vec<String> {
        // TODO(gil): improve the complexity of this function. Right now the line builder is
        // entirely cloned for each protected zone, which results in a worst case complexity of
        // O(n*m) where n is the line length and m is the number of protected zones. The actual
        // complexity is lower since the line is broken into smaller pieces and each one is handled
        // separately.
        let mut sub_builders = self.break_line_tree_single_level(max_line_width, tab_size);
        // If the line was not broken into several lines (i.e. only one sub_builder), open the
        // highest precedence protected zone and try to break again.
        while sub_builders.len() == 1 {
            // Break the line according to the break_line_points.
            // TODO(Gil): remove the "contains_break_line_points" and return from the breaking
            // function whether it broke any break points.
            if sub_builders[0].contains_break_line_points() {
                sub_builders =
                    sub_builders[0].break_line_tree_single_level(max_line_width, tab_size)
            } else if sub_builders[0].contains_protected_zone() {
                // No break_line_points, open the highest precedence protected zone.
                sub_builders = vec![sub_builders[0].open_protected_zone()];
            } else {
                // All break line points were already broken or removed.
                // TODO(Gil): Propagate error to user if line is still too long.
                return vec![self.to_string()];
            }
        }
        // Keep breaking recursively the new lines.
        sub_builders
            .iter()
            .flat_map(|tree| tree.break_line_tree(max_line_width, tab_size))
            .collect()
    }
    /// Breaks the LineTree once into a vector of LineTrees according to the highest precedence
    /// (lowest precedence number) break line point found in the LineTree.
    fn break_line_tree_single_level(
        &self,
        max_line_width: usize,
        tab_size: usize,
    ) -> Vec<LineBuilder> {
        let Some(break_line_point_properties) = self.get_next_break_properties() else {
            return vec![self.clone()];
        };
        let mut breaking_positions =
            self.get_break_point_indices_by_precedence(break_line_point_properties.precedence);
        if break_line_point_properties.is_single_breakpoint {
            // If the break line point is a single breakpoint, search for the last one which fits
            // in the line, and remove all the others.
            let mut last_break_point_index = breaking_positions.len() - 1;
            let mut first_break_point_index = 0;
            while first_break_point_index < last_break_point_index {
                let middle_break_point_index =
                    (first_break_point_index + last_break_point_index).div_ceil(2);
                let middle_break_point = breaking_positions[middle_break_point_index];
                let middle_break_point_width = self.width_between(0, middle_break_point);
                if middle_break_point_width <= max_line_width {
                    first_break_point_index = middle_break_point_index;
                } else {
                    last_break_point_index = middle_break_point_index - 1;
                }
            }
            breaking_positions = vec![breaking_positions[first_break_point_index]];
        }
        if self.width() <= max_line_width && break_line_point_properties.is_optional {
            return vec![self.remove_all_optional_break_line_points()];
        }
        let base_indent = self.get_leading_indent();
        let mut trees: Vec<LineBuilder> = vec![];
        let n_children = self.children.len();
        // Dummy break line point, simplifies the loop.
        breaking_positions.push(n_children);
        let n_break_points = breaking_positions.len();

        let mut current_line_start = 0;
        // Iterate over the break line points and collect each part between them into one new
        // LineBuilder.
        for (i, current_line_end) in breaking_positions.iter().enumerate() {
            let added_indent = match break_line_point_properties.break_indentation {
                BreakLinePointIndentation::Indented if i != 0 => tab_size,
                BreakLinePointIndentation::IndentedWithTail
                    if i != 0 && i != n_break_points - 1 =>
                {
                    tab_size
                }
                _ => 0,
            };
            // If a comment follows the last IndentedWithTail break point, it should also be
            // indented.
            let mut comment_only_added_indent = if let BreakLinePointIndentation::IndentedWithTail =
                break_line_point_properties.break_indentation
            {
                if i == n_break_points - 1 { tab_size } else { 0 }
            } else {
                0
            };
            let cur_indent = base_indent + added_indent;
            trees.push(LineBuilder::new(cur_indent));
            for child in &self.children[current_line_start..*current_line_end] {
                match child {
                    LineComponent::Indent(_) => {}
                    LineComponent::Space => {
                        // Ignore spaces at the start of a line
                        if !trees.last().unwrap().is_only_indents() {
                            trees.last_mut().unwrap().push_space();
                        }
                    }
                    LineComponent::Comment { content, is_trailing } if !is_trailing => {
                        trees.last_mut().unwrap().push_str(&" ".repeat(comment_only_added_indent));
                        let formatted_comment = format_leading_comment(
                            content,
                            cur_indent + comment_only_added_indent,
                            max_line_width,
                        );
                        trees.last_mut().unwrap().push_child(LineComponent::Comment {
                            content: formatted_comment,
                            is_trailing: *is_trailing,
                        });
                    }
                    _ => trees.last_mut().unwrap().push_child(child.clone()),
                }
                // Indent the comment only if it directly follows the break point.
                if !child.is_trivia() {
                    comment_only_added_indent = 0;
                }
            }
            if let Some(LineComponent::BreakLinePoint(cur_break_line_points_properties)) =
                self.children.get(*current_line_end)
                && cur_break_line_points_properties.is_comma_if_broken()
            {
                trees.last_mut().unwrap().push_str(",");
            }
            current_line_start = *current_line_end + 1;
        }
        trees
    }

    /// Returns a reference to the currently active builder.
    fn get_active_builder_mut(&mut self) -> &mut LineBuilder {
        // Split into two match statements since self is mutably borrowed in the second match,
        // and thus a mutable ref to self can't be returned in it.
        match self.children.last() {
            Some(LineComponent::ProtectedZone { builder: sub_builder, .. })
                if sub_builder.is_open => {}
            _ => {
                return self;
            }
        }
        match self.children.last_mut() {
            Some(LineComponent::ProtectedZone { builder: sub_builder, .. })
                if sub_builder.is_open =>
            {
                sub_builder.get_active_builder_mut()
            }
            _ => {
                unreachable!("This case is covered in the first match.")
            }
        }
    }
    /// Creates a string of the code represented in the builder. The string may represent
    /// several lines (separated by '\n'), where each line length is
    /// less than max_line_width (if possible).
    pub fn build(&self, max_line_width: usize, tab_size: usize) -> String {
        let mut lines = self.break_line_tree(max_line_width, tab_size);
        // Removing extra trailing newlines.
        while lines.last().is_some_and(|line| line.is_empty()) {
            lines.pop();
        }
        lines.iter().join("\n") + "\n"
    }
    /// Returns the highest protected zone precedence (minimum number) from within all the protected
    /// zones which are direct children of this builder, or None if there are no protected zones
    /// direct-children.
    fn get_highest_protected_zone_precedence(&self) -> Option<usize> {
        self.children
            .iter()
            .filter_map(|child| {
                if let LineComponent::ProtectedZone { precedence, .. } = child {
                    Some(*precedence)
                } else {
                    None
                }
            })
            .min()
    }
    /// Creates a new LineBuilder where the first subchild which is a protected zone, is now
    /// unprotected.
    fn open_protected_zone(&self) -> LineBuilder {
        let mut unprotected_builder = LineBuilder::default();
        let mut first_protected_zone_found = false;
        let highest_precedence = self
            .get_highest_protected_zone_precedence()
            .expect("Tried to unprotect a line builder with no protected zones.");
        for child in &self.children {
            match child {
                LineComponent::ProtectedZone { builder: sub_tree, precedence }
                    if *precedence == highest_precedence && !first_protected_zone_found =>
                {
                    first_protected_zone_found = true;
                    for sub_child in &sub_tree.children {
                        unprotected_builder.push_child(sub_child.clone());
                    }
                }
                _ => unprotected_builder.push_child(child.clone()),
            }
        }
        unprotected_builder
    }
    /// Returns whether or not the line contains a protected zone.
    fn contains_protected_zone(&self) -> bool {
        self.children.iter().any(|child| matches!(child, LineComponent::ProtectedZone { .. }))
    }
    /// Returns whether the line currently ends with a non-empty token, looking into protected zones
    /// and skipping break points that add no space if not broken.
    /// Returns None if nothing that decides it was found.
    fn ends_with_token(&self) -> Option<bool> {
        for child in self.pending_break_line_points.iter().rev().chain(self.children.iter().rev()) {
            match child {
                LineComponent::Token(s) => return Some(!s.is_empty()),
                LineComponent::ProtectedZone { builder, .. } => {
                    if let Some(res) = builder.ends_with_token() {
                        return Some(res);
                    }
                }
                LineComponent::BreakLinePoint(properties) if !properties.space_if_not_broken => {}
                _ => return Some(false),
            }
        }
        None
    }
    /// Returns whether the line contains only indents.
    fn is_only_indents(&self) -> bool {
        !self.children.iter().any(|child| !matches!(child, LineComponent::Indent { .. }))
    }
    fn get_leading_indent(&self) -> usize {
        let mut leading_indent = 0;
        let mut children_iter = self.children.iter();
        while let Some(LineComponent::Indent(indent_size)) = children_iter.next() {
            leading_indent += indent_size
        }
        leading_indent
    }
    /// Returns whether the line contains a break point.
    fn contains_break_line_points(&self) -> bool {
        self.children.iter().any(|child| matches!(child, LineComponent::BreakLinePoint(_)))
    }
    // Removes all the break line points.
    fn remove_all_optional_break_line_points(&self) -> LineBuilder {
        LineBuilder {
            children: self
                .children
                .iter()
                .map(|child| match child {
                    LineComponent::BreakLinePoint(node_properties)
                        if node_properties.is_optional =>
                    {
                        if node_properties.space_if_not_broken {
                            LineComponent::Space
                        } else {
                            LineComponent::Token("".to_string())
                        }
                    }
                    _ => child.clone(),
                })
                .collect_vec(),
            is_open: true,
            pending_break_line_points: vec![],
        }
    }
}
/// Represents a comment line in the code.
#[derive(Clone, PartialEq, Eq)]
struct CommentLine {
    /// The number of slashes in the comment prefix.
    n_slashes: usize,
    /// The number of exclamation marks in the comment prefix.
    n_exclamations: usize,
    /// The number of leading spaces in the comment prefix.
    n_leading_spaces: usize,
    /// The content of the comment.
    content: String,
}

impl CommentLine {
    /// Creates a new comment prefix.
    pub fn from_string(mut comment_line: String) -> Self {
        comment_line = comment_line.trim().to_string();
        let n_slashes = comment_line.chars().take_while(|c| *c == '/').count();
        comment_line = comment_line.chars().skip(n_slashes).collect();
        let n_exclamations = comment_line.chars().take_while(|c| *c == '!').count();
        comment_line = comment_line.chars().skip(n_exclamations).collect();
        let n_leading_spaces = comment_line.chars().take_while(|c| *c == ' ').count();
        let content = comment_line.chars().skip(n_leading_spaces).collect();
        Self { n_slashes, n_exclamations, n_leading_spaces, content }
    }
    /// Returns true if the comment prefix is the same as the other comment prefix.
    pub fn is_same_prefix(&self, other: &Self) -> bool {
        self.n_slashes == other.n_slashes
            && self.n_exclamations == other.n_exclamations
            && self.n_leading_spaces == other.n_leading_spaces
    }
    /// Returns true if the comment ends with an alphanumeric character, or a comma, indicating that
    /// the next line is probably a continuation of the comment, and thus in case of a line break it
    /// should prepend the content of the next line.
    pub fn is_open_line(&self) -> bool {
        self.content.ends_with(|c: char| c.is_alphanumeric() || c == ',')
    }
}

impl fmt::Display for CommentLine {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{}{}{}{}",
            "/".repeat(self.n_slashes),
            "!".repeat(self.n_exclamations),
            " ".repeat(self.n_leading_spaces),
            self.content.trim()
        )
    }
}

/// Formats a comment to fit in the line width. Line breaks the user wrote are preserved, as it is
/// not clear when to merge two lines the user chose to write separately; the only merges are of
/// continuation lines that the formatter itself broke off an over-long open line (see the
/// `is_open_line` check below).
fn format_leading_comment(content: &str, cur_indent: usize, max_line_width: usize) -> String {
    let mut formatted_comment = String::new();
    let mut prev_comment_line = CommentLine::from_string("".to_string());
    let append_line = |formatted_comment: &mut String, comment_line: &CommentLine| {
        formatted_comment.push_str(&" ".repeat(cur_indent));
        formatted_comment.push_str(&comment_line.to_string());
        formatted_comment.push('\n');
    };
    let mut last_line_broken = false;
    for line in content.lines() {
        let orig_comment_line = CommentLine::from_string(line.to_string());
        // Saturate: the prefix (indent + slashes + exclamations + leading spaces) can exceed
        // `max_line_width` for a deeply-indented or many-slash comment, which would underflow.
        let max_comment_width = max_line_width
            .saturating_sub(cur_indent)
            .saturating_sub(orig_comment_line.n_slashes)
            .saturating_sub(orig_comment_line.n_exclamations)
            .saturating_sub(orig_comment_line.n_leading_spaces);
        // The current line is initialized with the previous line only if it was broken (to avoid
        // merging user separated lines).
        let mut current_line = if last_line_broken
            && prev_comment_line.is_open_line()
            && prev_comment_line.is_same_prefix(&orig_comment_line)
        {
            prev_comment_line.content += " ";
            prev_comment_line
        } else {
            append_line(&mut formatted_comment, &prev_comment_line);
            CommentLine { content: "".to_string(), ..orig_comment_line }
        };
        last_line_broken = false;
        for word in orig_comment_line.content.split(' ') {
            if current_line.content.is_empty()
                || current_line.content.len() + word.len() <= max_comment_width
            {
                current_line.content.push_str(word);
                current_line.content.push(' ');
            } else {
                append_line(&mut formatted_comment, &current_line);
                last_line_broken = true;
                current_line = CommentLine { content: word.to_string(), ..current_line };
                current_line.content.push(' ');
            }
        }
        prev_comment_line = CommentLine {
            n_slashes: orig_comment_line.n_slashes,
            n_exclamations: orig_comment_line.n_exclamations,
            n_leading_spaces: orig_comment_line.n_leading_spaces,
            content: current_line.content.trim().to_string(),
        };
    }
    append_line(&mut formatted_comment, &prev_comment_line);
    // Remove the leading spaces of the first line, as they are added by the LineBuilder for the
    // first line.
    formatted_comment.trim().to_string()
}

/// A struct holding all the data of the pending line to be emitted.
struct PendingLineState {
    /// Intermediate representation of the text to be emitted.
    line_buffer: LineBuilder,
    /// Should the next space between tokens be ignored.
    prevent_next_space: bool,
}

impl PendingLineState {
    pub fn new() -> Self {
        Self { line_buffer: LineBuilder::default(), prevent_next_space: true }
    }
}

/// Represents the break line points before and after a syntax node.
pub enum BreakLinePointsPositions {
    Leading(BreakLinePointProperties),
    Trailing(BreakLinePointProperties),
    Both { leading: BreakLinePointProperties, trailing: BreakLinePointProperties },
    List { properties: BreakLinePointProperties, breaking_frequency: usize },
    None,
}

impl BreakLinePointsPositions {
    pub fn new_symmetric(break_line_point_properties: BreakLinePointProperties) -> Self {
        Self::Both {
            leading: break_line_point_properties.clone(),
            trailing: break_line_point_properties,
        }
    }
    pub fn leading(&self) -> Option<BreakLinePointProperties> {
        match self {
            Self::Leading(properties) | Self::Both { leading: properties, .. } => {
                Some(properties.clone())
            }
            _ => None,
        }
    }
    pub fn trailing(&self) -> Option<BreakLinePointProperties> {
        match self {
            Self::Trailing(properties) | Self::Both { trailing: properties, .. } => {
                Some(properties.clone())
            }
            _ => None,
        }
    }
}

/// Data for the handling of the formatting spacing in nodes where the formatting is ignored.
/// This is needed since spacing is handled in the formatting of terminals, and in nodes where the
/// formatting is ignored, the formatter does not reach the terminals.
pub struct IgnoreFormattingSpacingData {
    pub(crate) add_space_before: bool,
    pub(crate) prevent_space_after: bool,
}

// TODO(spapini): Introduce the correct types here, to reflect the "applicable" nodes types.
pub trait SyntaxNodeFormat {
    /// Returns true if a token should never have a space before it.
    fn force_no_space_before(&self, db: &dyn Database) -> bool;
    /// Returns true if a token should never have a space after it.
    fn force_no_space_after(&self, db: &dyn Database) -> bool;
    /// Returns the number of allowed empty lines between two consecutive children of this node.
    fn allowed_empty_between(&self, db: &dyn Database) -> usize;
    /// Returns the break point properties before and after a specific node if a break point should
    /// exist, otherwise returns None.
    fn get_wrapping_break_line_point_properties(
        &self,
        db: &dyn Database,
    ) -> BreakLinePointsPositions;
    /// Returns the breaking position between the children of a syntax node.
    fn get_internal_break_line_point_properties(
        &self,
        db: &dyn Database,
        config: &FormatterConfig,
    ) -> BreakLinePointsPositions;
    /// If self is a protected zone, returns its precedence (highest precedence == lowest number).
    /// Otherwise, returns None.
    fn get_protected_zone_precedence(&self, db: &dyn Database) -> Option<usize>;
    fn should_skip_terminal(&self, db: &dyn Database) -> bool;
    /// Returns the sorting kind of the syntax node. This method will be used to sections in the
    /// syntax tree.
    fn as_sort_kind(&self, db: &dyn Database) -> SortKind;
    /// Gets a syntax node and returns Some if the formatting should be kept as it.
    fn should_ignore_node_format(&self, db: &dyn Database) -> Option<IgnoreFormattingSpacingData>;
}

pub struct FormatterImpl<'a> {
    db: &'a dyn Database,
    config: FormatterConfig,
    /// A buffer for the current line.
    line_state: PendingLineState,
    /// The number of empty lines allowed after the current node.
    empty_lines_allowance: usize,
    /// Indicates whether the current line only consists of whitespace tokens (since the last
    /// newline).
    is_current_line_whitespaces: bool,
    /// Indicates whether the last element handled was a comment.
    is_last_element_comment: bool,
    /// Whether the node being formatted came from a macro call's token tree, where a trailing
    /// separator is matcher-visible and therefore kept exactly as written.
    in_macro_token_tree: bool,
}
impl<'a> FormatterImpl<'a> {
    pub fn new(db: &'a dyn Database, config: FormatterConfig) -> Self {
        Self {
            db,
            config,
            line_state: PendingLineState::new(),
            empty_lines_allowance: 0,
            is_current_line_whitespaces: true,
            is_last_element_comment: false,
            in_macro_token_tree: false,
        }
    }
    /// Gets a root of a syntax tree and returns the formatted string of the code it represents.
    pub fn get_formatted_string(&mut self, syntax_node: &SyntaxNode<'a>) -> String {
        self.format_node(syntax_node);
        self.line_state.line_buffer.build(self.config.max_line_length, self.config.tab_size)
    }
    /// Appends a formatted string, representing the syntax_node, to the result.
    /// Should be called with a root syntax node to format a file.
    fn format_node(&mut self, syntax_node: &SyntaxNode<'a>) {
        // If we encounter a token tree node, i.e. a macro, we try to parse it as a
        // [ast::WrappedArgList] (the syntax kind of legacy macro calls). If successful, we
        // format the wrapped arg list according to the rules of wrapped arg lists, otherwise we
        // keep it as written.
        // TODO(Gil): Consider if we want to keep this behavior when general macro support is added.
        let mut keep_as_written = false;
        if syntax_node.kind(self.db) == SyntaxKind::TokenTreeNode {
            let as_wrapped_arg_list = token_tree_as_wrapped_arg_list(
                TokenTreeNode::from_syntax_node(self.db, *syntax_node),
                self.db,
            );
            let file_id = syntax_node.stable_ptr(self.db).file_id(self.db);

            if let Some(wrapped_arg_list) = as_wrapped_arg_list {
                let new_syntax_node = SyntaxNode::new_detached_root_with_offset(
                    self.db,
                    file_id,
                    wrapped_arg_list.0,
                    Some(syntax_node.offset(self.db)),
                );
                let outer_in_macro_token_tree = self.in_macro_token_tree;
                self.in_macro_token_tree = true;
                self.format_node(&new_syntax_node);
                self.in_macro_token_tree = outer_in_macro_token_tree;
                return;
            }
            // Formatting its tokens one by one, without their syntax, mangles them (e.g.
            // `foo::<u8>(1)` becomes `foo::< u8 > (1)`), so the token tree is kept as written.
            keep_as_written = true;
        }
        if syntax_node.text(self.db).is_some() {
            panic!("Token reached before terminal.");
        }
        let protected_zone_precedence = syntax_node.get_protected_zone_precedence(self.db);
        let node_break_points = syntax_node.get_wrapping_break_line_point_properties(self.db);
        self.append_break_line_point(node_break_points.leading());
        if let Some(precedence) = protected_zone_precedence {
            self.line_state.line_buffer.open_sub_builder(precedence);
        }
        if syntax_node.force_no_space_before(self.db) {
            self.line_state.prevent_next_space = true;
        }
        let ignore_format = if keep_as_written {
            Some(IgnoreFormattingSpacingData {
                add_space_before: false,
                prevent_space_after: false,
            })
        } else {
            syntax_node.should_ignore_node_format(self.db)
        };
        if let Some(spacing_data) = ignore_format {
            if spacing_data.add_space_before && !self.line_state.prevent_next_space {
                self.line_state.line_buffer.push_space();
            }
            // The trailing trivia is formatted separately, so a trailing comment ends the line
            // instead of swallowing the tokens that follow it.
            let mut text_span = TextSpan {
                end: syntax_node.span_end_without_trivia(self.db),
                ..syntax_node.span(self.db)
            };
            // A token tree's leading trivia (e.g. a comment between `!` and the delimiter) is
            // formatted as such, so it is separated from the preceding token.
            if keep_as_written && let Some(first_terminal) = syntax_node.tokens(self.db).next() {
                let [leading, _, _] = first_terminal.get_children(self.db) else {
                    panic!("Terminal node should have 3 children.");
                };
                self.format_trivia(ast::Trivia::from_syntax_node(self.db, *leading), true);
                text_span.start = syntax_node.span_start_without_trivia(self.db);
            }
            self.line_state
                .line_buffer
                .push_str(syntax_node.get_text_of_span(self.db, text_span).trim());
            self.line_state.prevent_next_space = spacing_data.prevent_space_after;
            self.is_current_line_whitespaces = false;
            self.is_last_element_comment = false;
            if let Some(last_terminal) = syntax_node
                .tokens(self.db)
                .filter(|t| t.width(self.db) != TextWidth::default())
                .last()
            {
                let [_, _, trailing] = last_terminal.get_children(self.db) else {
                    panic!("Terminal node should have 3 children.");
                };
                self.format_trivia(ast::Trivia::from_syntax_node(self.db, *trailing), false);
            }
        } else if syntax_node.kind(self.db).is_terminal() {
            self.format_terminal(syntax_node);
        } else {
            self.format_internal(syntax_node);
        }
        if syntax_node.force_no_space_after(self.db) {
            self.line_state.prevent_next_space = true;
        }
        if protected_zone_precedence.is_some() {
            self.line_state.line_buffer.close_sub_builder();
        }
        if let Some(mut trailing_break_point) = node_break_points.trailing() {
            if self.is_last_element_comment || self.in_macro_token_tree {
                trailing_break_point.unset_comma_if_broken();
            }
            self.append_break_line_point(Some(trailing_break_point));
        }
    }

    /// Formats an internal node and appends the formatted string to the result.
    fn format_internal(&mut self, syntax_node: &SyntaxNode<'a>) {
        let allowed_empty_between = syntax_node.allowed_empty_between(self.db);
        let internal_break_line_points_positions =
            syntax_node.get_internal_break_line_point_properties(self.db, &self.config);
        // TODO(ilya): consider not copying here.
        let mut children = syntax_node.get_children(self.db).to_vec();
        let n_children = children.len();

        if self.config.merge_use_items {
            self.merge_use_items(&mut children);
        }

        if self.config.sort_module_level_items {
            self.sort_items_sections(&mut children);
            if let SyntaxKind::UsePathList = syntax_node.kind(self.db) {
                self.sort_inner_use_path(&mut children);
            }
        }

        // Format each child node, inserting breaks where specified.
        for (i, child) in children.iter().enumerate() {
            if child.width(self.db) == TextWidth::default() {
                if child.kind(self.db) == SyntaxKind::StatementList
                    && let Some(rbrace) = children.get(i + 1)
                    && !self.has_only_whitespace_trivia(
                        &ast::TerminalRBrace::from_syntax_node(self.db, *rbrace)
                            .leading_trivia(self.db)
                            .as_syntax_node(),
                    )
                {
                    self.line_state.line_buffer.push_space();
                }
                continue;
            }

            self.format_node(child);

            if let BreakLinePointsPositions::List { properties, breaking_frequency } =
                &internal_break_line_points_positions
                && i % breaking_frequency == breaking_frequency - 1
                && i < n_children - 1
            {
                self.append_break_line_point(Some(properties.clone()));
            }
            self.empty_lines_allowance = allowed_empty_between;
        }
    }

    /// Merges `use` statements within a given set of syntax nodes, organizing and deduplicating
    /// them into a clean, structured format.
    fn merge_use_items(&mut self, children: &mut Vec<SyntaxNode<'a>>) {
        let mut new_children = Vec::new();
        let db = self.db;

        for (section_kind, section_nodes) in extract_sections(children, db) {
            if section_kind != SortKind::UseItem {
                new_children.extend(section_nodes.iter().cloned());
                continue;
            }
            /// Accumulated state for merging a run of `use` items within a single section.
            struct MergeInfo<'a> {
                /// The leading trivia of the first mergeable `use` item.
                leading_trivia: &'a str,
                /// The merged paths, keyed by their shared decorations (attributes + visibility).
                decoration_to_use_tree: OrderedHashMap<String, UseTree>,
                /// Items that are not part of the merge to be emitted after the merged block.
                trailing_nodes: Vec<SyntaxNode<'a>>,
            }
            let mut merge_info = None::<MergeInfo<'a>>;

            for node in section_nodes {
                let mut push_non_merge_node = || match &mut merge_info {
                    Some(info) => info.trailing_nodes.push(*node),
                    None => new_children.push(*node),
                };
                if !self.has_only_whitespace_trivia(node)
                    || node.should_ignore_node_format(db).is_some()
                {
                    push_non_merge_node();
                    continue;
                }

                let use_item = ast::ItemUse::from_syntax_node(db, *node);
                if !matches!(use_item.dollar(db), ast::OptionTerminalDollar::Empty(_)) {
                    push_non_merge_node();
                    continue;
                }
                let merge_info = merge_info.get_or_insert_with(|| {
                    let span = TextSpan::new(node.offset(db), node.span_start_without_trivia(db));
                    MergeInfo {
                        leading_trivia: node.get_text_of_span(db, span),
                        decoration_to_use_tree: Default::default(),
                        trailing_nodes: Default::default(),
                    }
                });
                let decorations = chain!(
                    use_item.attributes(db).elements(db).map(|e| e.as_syntax_node()),
                    [use_item.visibility(db).as_syntax_node()]
                )
                .map(|n| n.get_text_without_trivia(db).long(db).as_str())
                .join("\n");

                let tree = merge_info.decoration_to_use_tree.entry(decorations).or_default();
                tree.insert_path(OwnedUsePath::from_ast(db, &use_item.use_path(db)));
            }

            let Some(merge_info) = merge_info else {
                continue;
            };
            let mut merged_uses: Vec<_> = merge_info
                .decoration_to_use_tree
                .into_iter()
                .flat_map(|(decorations, mut tree)| {
                    tree.organize_self_imports();
                    tree.create_merged_use_items(self.config.allow_duplicate_uses)
                        .into_iter()
                        .map(move |path| (decorations.clone(), path))
                })
                .collect();
            // The merged statements are reordered by the sorting that follows, so emit them in
            // sorted order here, letting the leading trivia stay with the first statement.
            if self.config.sort_module_level_items {
                merged_uses.sort_by(|(_, a), (_, b)| a.cmp(b));
            }
            let merged_uses = merged_uses.iter().format_with("", |(decorations, path), f| {
                f(&format_args!("{decorations} use {path};\n"))
            });

            // Create a virtual file ID for the formatted statements.
            let file_id = FileLongId::Virtual(VirtualFile {
                parent: None,
                name: SmolStrId::from(db, "parser_input"),
                content: SmolStrId::from(db, format!("{}{merged_uses}", merge_info.leading_trivia)),
                code_mappings: [].into(),
                kind: FileKind::Module,
                original_item_removed: false,
            })
            .intern(db);

            let mut ignored_diags = DiagnosticsBuilder::<ParserDiagnostic<'_>>::default();
            let contents = db.file_content(file_id).unwrap();

            // Add merged children to the new_children list.
            let items = Parser::parse_file(db, &mut ignored_diags, file_id, contents).items(db);
            new_children.extend(chain!(
                items.as_syntax_node().get_children(db).iter().copied(),
                merge_info.trailing_nodes
            ));
        }

        *children = new_children;
    }

    /// Returns whether the node has only whitespace trivia.
    fn has_only_whitespace_trivia(&self, node: &SyntaxNode<'_>) -> bool {
        node.descendants(self.db).all(|descendant| {
            if let Some(trivia) = ast::Trivia::cast(self.db, descendant) {
                trivia.elements(self.db).all(|element| {
                    matches!(element, ast::Trivium::Whitespace(_) | ast::Trivium::Newline(_))
                })
            } else {
                true
            }
        })
    }

    /// Sorting function for `UsePathMulti` children.
    fn sort_inner_use_path(&self, children: &mut Vec<SyntaxNode<'_>>) {
        // If any child has non-trivial trivia, do not sort.
        if children.iter().any(|child| !self.has_only_whitespace_trivia(child)) {
            return;
        }
        // Split list into `use` path parts and TokenComma.
        let (mut sorted_elements, commas): (Vec<_>, Vec<_>) =
            children.drain(..).partition(|node| node.kind(self.db) != SyntaxKind::TerminalComma);

        // Sort the filtered nodes by comparing their `UsePath`.
        sorted_elements.sort_by(|a_node, b_node| {
            let a_use_path = extract_use_path(a_node, self.db);
            let b_use_path = extract_use_path(b_node, self.db);

            match (a_use_path, b_use_path) {
                (Some(a_path), Some(b_path)) => OwnedUsePath::from_ast(self.db, &a_path)
                    .cmp(&OwnedUsePath::from_ast(self.db, &b_path)),
                (None, Some(_)) => Ordering::Less,
                (Some(_), None) => Ordering::Greater,
                (None, None) => Ordering::Equal,
            }
        });

        // Intersperse the sorted elements with commas.
        *children = itertools::Itertools::intersperse_with(sorted_elements.into_iter(), || {
            commas.first().cloned().unwrap()
        })
        .collect();
    }

    /// Sorting function for module-level items.
    fn sort_items_sections(&self, children: &mut Vec<SyntaxNode<'a>>) {
        let sections = extract_sections(children, self.db);
        let mut sorted_children: Vec<SyntaxNode<'a>> = Vec::with_capacity(children.len());
        for (section_kind, section_nodes) in sections {
            match section_kind {
                SortKind::Module => {
                    // Sort `Module` items alphabetically by their name.
                    let mut sorted_section = section_nodes.to_vec();
                    sorted_section.sort_by_key(|node| {
                        ast::ItemModule::from_syntax_node(self.db, *node)
                            .name(self.db)
                            .text(self.db)
                            .long(self.db)
                    });
                    sorted_children.extend(sorted_section);
                }
                SortKind::UseItem => {
                    // Sort `UseItem` items based on their use paths.
                    let mut sorted_section = section_nodes.to_vec();
                    sort_use_items(&mut sorted_section, self.db);
                    sorted_children.extend(sorted_section);
                }
                SortKind::Immovable => {
                    sorted_children.extend(section_nodes.iter().cloned());
                }
            }
        }

        *children = sorted_children;
    }

    /// Formats a terminal node and appends the formatted string to the result.
    fn format_terminal(&mut self, syntax_node: &SyntaxNode<'a>) {
        // TODO(spapini): Introduce a Terminal and a Token enum in ast.rs to make this cleaner.
        let children = syntax_node.get_children(self.db);
        let [leading, token, trailing] = children else {
            panic!("Terminal node should have 3 children.");
        };
        // The first newlines is the leading trivia correspond exactly to empty lines.
        self.format_trivia(ast::Trivia::from_syntax_node(self.db, *leading), true);
        // A trailing separator in a macro call's token tree is kept as written - see
        // `in_macro_token_tree` - so the layout-driven skip of a trailing comma does not apply.
        if !syntax_node.should_skip_terminal(self.db)
            || (self.in_macro_token_tree && syntax_node.kind(self.db) == SyntaxKind::TerminalComma)
        {
            self.format_token(token);
        }
        self.format_trivia(ast::Trivia::from_syntax_node(self.db, *trailing), false);
    }
    /// Appends a trivia node (if needed) to the result.
    fn format_trivia(&mut self, trivia: syntax::node::ast::Trivia<'a>, is_leading: bool) {
        for trivium in trivia.elements(self.db) {
            match trivium {
                ast::Trivium::SingleLineComment(_)
                | ast::Trivium::SingleLineDocComment(_)
                | ast::Trivium::SingleLineInnerComment(_) => {
                    // A leading comment may still be printed right after the previous token, so it
                    // must be separated from it - e.g. `/` followed by `// c` would become `/// c`.
                    // A trailing comment is always separated, unless the line already ends with a
                    // space, e.g. the unbroken break point after `=`.
                    let ends_with_token = self.line_state.line_buffer.ends_with_token();
                    let needs_space = if is_leading {
                        ends_with_token == Some(true)
                    } else {
                        ends_with_token != Some(false)
                    };
                    if needs_space {
                        self.line_state.line_buffer.push_space();
                    }
                    self.line_state
                        .line_buffer
                        .push_comment(trivium.as_syntax_node().get_text(self.db), !is_leading);
                    self.is_current_line_whitespaces = false;
                    self.empty_lines_allowance = 1;
                    self.is_last_element_comment = true;
                }
                ast::Trivium::Whitespace(_) => {}
                ast::Trivium::Newline(_) => {
                    if self.empty_lines_allowance > 0 && self.is_current_line_whitespaces {
                        self.empty_lines_allowance -= 1;
                        self.line_state.line_buffer.push_empty_line_break_line_point();
                    }
                    self.is_current_line_whitespaces = true;
                }
                ast::Trivium::Skipped(_) => {
                    self.format_token(&trivium.as_syntax_node());
                }
                ast::Trivium::SkippedNode(node) => {
                    self.format_node(&node.as_syntax_node());
                }
            }
        }
    }
    /// Formats a token node and appends it to the result.
    /// Assumes the given SyntaxNode is a token.
    fn format_token(&mut self, syntax_node: &SyntaxNode<'_>) {
        let text = syntax_node.text(self.db).unwrap().long(self.db);
        if !syntax_node.force_no_space_before(self.db) && !self.line_state.prevent_next_space {
            self.line_state.line_buffer.push_space();
        }
        self.line_state.prevent_next_space = syntax_node.force_no_space_after(self.db);
        if syntax_node.kind(self.db) != SyntaxKind::TokenWhitespace {
            self.is_current_line_whitespaces = false;
        }
        let node_break_points = syntax_node.get_wrapping_break_line_point_properties(self.db);
        self.append_break_line_point(node_break_points.leading());
        self.line_state.line_buffer.push_str(text);
        self.append_break_line_point(node_break_points.trailing());
        self.is_last_element_comment = false;
    }
    fn append_break_line_point(&mut self, properties: Option<BreakLinePointProperties>) {
        if let Some(properties) = properties {
            self.line_state.line_buffer.push_break_line_point(properties);
            self.line_state.prevent_next_space = true;
        }
    }
}

/// Sorts `use` item nodes based on their use paths.
fn sort_use_items<'a>(nodes: &mut [SyntaxNode<'a>], db: &'a dyn Database) {
    nodes.sort_by_cached_key(|node| {
        OwnedUsePath::from_ast(db, &ast::ItemUse::from_syntax_node(db, *node).use_path(db))
    });
}

/// Compares two names, with special handling for the glob `*` (first), `self` (first) and
/// `super`/`crate` (last).
fn compare_names(a: &str, b: &str) -> Ordering {
    match (a, b) {
        ("*", "*") => Ordering::Equal,
        ("*", _) => Ordering::Less,
        (_, "*") => Ordering::Greater,
        ("super" | "crate", "super" | "crate") => a.cmp(b),
        ("self", "self") => Ordering::Equal,
        ("super" | "crate", _) | (_, "self") => Ordering::Greater,
        (_, "super" | "crate") | ("self", _) => Ordering::Less,
        _ => a.cmp(b),
    }
}

/// Helper function to extract `UsePath` from a `SyntaxNode`.
fn extract_use_path<'a>(node: &SyntaxNode<'a>, db: &'a dyn Database) -> Option<ast::UsePath<'a>> {
    match node.kind(db) {
        SyntaxKind::UsePathLeaf => {
            Some(ast::UsePath::Leaf(ast::UsePathLeaf::from_syntax_node(db, *node)))
        }
        SyntaxKind::UsePathSingle => {
            Some(ast::UsePath::Single(ast::UsePathSingle::from_syntax_node(db, *node)))
        }
        SyntaxKind::UsePathMulti => {
            Some(ast::UsePath::Multi(ast::UsePathMulti::from_syntax_node(db, *node)))
        }
        SyntaxKind::UsePathStar => {
            Some(ast::UsePath::Star(ast::UsePathStar::from_syntax_node(db, *node)))
        }
        _ => None,
    }
}

/// A trait for extracting identifiers from UsePathLeaf and UsePathSingle.
trait IdentExtractor<'a> {
    /// Extracts the identifier and aliases from the syntax node, removing any trivia.
    fn extract_ident(&self, db: &'a dyn Database) -> &'a SmolStr;
    fn extract_alias(&self, db: &'a dyn Database) -> Option<&'a SmolStr>;
}
impl<'a> IdentExtractor<'a> for ast::UsePathLeaf<'a> {
    fn extract_ident(&self, db: &'a dyn Database) -> &'a SmolStr {
        self.ident(db).as_syntax_node().get_text_without_trivia(db).long(db)
    }

    fn extract_alias(&self, db: &'a dyn Database) -> Option<&'a SmolStr> {
        match self.alias_clause(db) {
            ast::OptionAliasClause::Empty(_) => None,
            ast::OptionAliasClause::AliasClause(alias_clause) => {
                Some(alias_clause.alias(db).as_syntax_node().get_text_without_trivia(db).long(db))
            }
        }
    }
}

impl<'a> IdentExtractor<'a> for ast::UsePathSingle<'a> {
    fn extract_ident(&self, db: &'a dyn Database) -> &'a SmolStr {
        self.ident(db).as_syntax_node().get_text_without_trivia(db).long(db)
    }

    fn extract_alias(&self, _db: &'a dyn Database) -> Option<&'a SmolStr> {
        None
    }
}

/// Extracts sections of syntax nodes based on their `SortKind`.
fn extract_sections<'a, 'b>(
    children: &'b [SyntaxNode<'a>],
    db: &dyn Database,
) -> Vec<(SortKind, &'b [SyntaxNode<'a>])> {
    let mut sections = Vec::new();
    let mut start_idx = 0;

    while start_idx < children.len() {
        let kind = children[start_idx].as_sort_kind(db);
        let mut end_idx = start_idx + 1;
        while end_idx < children.len() && kind == children[end_idx].as_sort_kind(db) {
            end_idx += 1;
        }
        sections.push((kind, &children[start_idx..end_idx]));
        start_idx = end_idx;
    }

    sections
}

/// Represents the kind of sections in the syntax tree that can be sorted.
/// Classify consecutive nodes into sections that are eligible for sorting.
#[derive(PartialEq, Eq)]
pub enum SortKind {
    /// Module items without body, e.g. `mod a;`.
    Module,

    /// Use items, e.g. `use a::b;` or `use c::{d, e as f};`.
    UseItem,

    /// Items that cannot be moved - would be skipped and not included in any sorted segment.
    Immovable,
}
