//! Solidity AST types.
//!
//! Leaf nodes that allocate nothing (`Identifier`, `ElementaryType`, `NumberLiteral`,
//! `BoolLiteral`, `Comment`, operators, qualifiers, keyword statements) take no allocator type
//! parameter. Nodes that allocate carry `A: Allocator = Global` as their last type parameter.
//! Inline `assembly` blocks embed [`paryul::ast::Block`] directly over the same allocator `A`.

mod comment;
#[cfg(any(feature = "std", feature = "alloc"))]
mod items;
#[cfg(any(feature = "std", feature = "alloc"))]
mod items_ops;
mod leaves;
#[cfg(any(feature = "std", feature = "alloc"))]
mod nodes;
#[cfg(any(feature = "std", feature = "alloc"))]
mod ops;

pub use comment::{Comment, CommentIter, CommentKind, comments_in, leading_natspec};
#[cfg(any(feature = "std", feature = "alloc"))]
pub use items::{
  ContractDefinition, ContractItem, EnumDefinition, ErrorDefinition, ErrorParameter,
  EventDefinition, EventParameter, FunctionDefinition, ImportAliases, ImportDirective, ImportKind,
  InheritanceSpecifier, ModifierDefinition, ModifierInvocation, OverrideSpecifier, SourceUnit,
  SourceUnitItem, StateVariableDeclaration, StructDefinition, StructMember, UsingDirective,
  UsingFunction, UsingKind, UsingTarget,
};
pub use leaves::{
  AssignOp, BinaryOp, BoolLiteral, BreakStatement, ContinueStatement, ContractKind, DataLocation,
  ElementaryType, ElementaryTypeKind, FunctionKind, Identifier, ImportAlias, ImportPath,
  ImportWildcard, NumberLiteral, PlaceholderStatement, PostfixOp, PragmaDirective, StateMutability,
  ThrowStatement, UnaryOp, UserDefinedOperator, UserDefinedValueTypeDefinition, VariableMutability,
  Visibility,
};
#[cfg(any(feature = "std", feature = "alloc"))]
pub use nodes::{
  ArrayTypeName, AssignExpression, BinaryExpression, Block, CallArguments, CallExpression,
  CallOptionsExpression, CatchClause, ConditionalExpression, DoWhileStatement, EmitStatement,
  Expression, ExpressionStatement, ForInit, ForStatement, FunctionTypeName, IdentifierPath,
  IfStatement, IndexAccessExpression, IndexRangeAccessExpression, InlineArrayExpression,
  InlineAssemblyStatement, Literal, MappingTypeName, MemberAccessExpression, NamedArgument,
  NamedArguments, NewExpression, ParameterDeclaration, PositionalArguments, PostfixExpression,
  ReturnStatement, RevertStatement, Statement, StringLiteral, TryStatement, TupleExpression,
  TypeName, UnaryExpression, VariableDeclaration, VariableDeclarationStatement,
  VariableDeclarationTarget, VariableDeclarationTuple, WhileStatement,
};
pub use tokora::types::Ident;
