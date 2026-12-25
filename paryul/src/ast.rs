//! Yul AST types.
//!
//! Leaf nodes that allocate nothing (`PathSegment`, `FunctionName`, `VariableName`, `Leave`,
//! `Break`, `Continue`, `Lit`) take no allocator type parameter. Nodes that allocate carry
//! `A: Allocator = Global` as their last type parameter.

mod leaves;
#[cfg(any(feature = "std", feature = "alloc"))]
mod nodes;
#[cfg(any(feature = "std", feature = "alloc"))]
mod ops;

pub use leaves::{FunctionName, PathSegment, VariableName};
pub use lexsol::{
  types::keywords::{Break, Continue, Leave},
  yul::Lit,
};
#[cfg(any(feature = "std", feature = "alloc"))]
pub use nodes::{
  Assignment, Block, Case, DefaultCase, Expression, ForStatement, FunctionCall, FunctionDefinition,
  FunctionDefinitionArguments, FunctionDefinitionReturnParameters, IfStatement,
  MultipleTargetsAssignment, MultipleVariablesDeclaration, Path, SingleTargetAssignment,
  SingleVariableDeclaration, Statement, SwitchCase, SwitchStatement, VariableDeclaration,
};
pub use tokora::types::Ident;
