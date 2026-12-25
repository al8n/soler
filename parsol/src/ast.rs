//! Solidity AST types.
//!
//! Leaf nodes that allocate nothing (`Identifier`, `ElementaryType`, `NumberLiteral`,
//! `BoolLiteral`, `Comment`, operators, qualifiers, keyword statements) take no allocator type
//! parameter. Nodes that allocate carry `A: Allocator = Global` as their last type parameter.
//! Inline `assembly` blocks embed [`paryul::ast::Block`] directly over the same allocator `A`.

mod comment;
mod leaves;
#[cfg(any(feature = "std", feature = "alloc"))]
mod nodes;
#[cfg(any(feature = "std", feature = "alloc"))]
mod ops;

pub use comment::{Comment, CommentIter, CommentKind, comments_in, leading_natspec};
pub use leaves::{
  AssignOp, BinaryOp, BoolLiteral, BreakStatement, ContinueStatement, DataLocation, ElementaryType,
  ElementaryTypeKind, Identifier, NumberLiteral, PlaceholderStatement, PostfixOp, StateMutability,
  ThrowStatement, UnaryOp, VariableMutability, Visibility,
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
