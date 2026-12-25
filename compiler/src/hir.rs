use crate::declarations::{self, Declarations, Reference, SpannedReference};
pub use builder::Builder;
use builder::VariableId;
use parser::expression::IntrinsicOperator;
use tokenizer::{Span, Spanned};

pub mod builder;

#[derive(Debug, Clone)]
pub struct Block {
    pub statements: Vec<Statement>,
    pub expression: Option<Typed<Expression>>,
}

#[derive(Debug, Clone)]
pub struct Assignment {
    pub left: Typed<Expression>,
    pub right: Typed<Expression>,
}

impl Assignment {
    pub const fn new(left: Typed<Expression>, right: Typed<Expression>) -> Self {
        Self { left, right }
    }
}

#[derive(Debug, Clone)]
pub enum Statement {
    Expression(Typed<Expression>),
    Assignment(Assignment),
    Let(VariableId, Typed<Expression>),
}

#[derive(Debug, Clone)]
pub struct BinaryIntrinsic {
    pub left: Typed<Expression>,
    pub right: Typed<Expression>,
    pub operator: IntrinsicOperator,
}

#[derive(Debug, Clone)]
pub struct If {
    pub condition: Typed<Expression>,
    pub then_branch: Block,
    pub else_branch: Block,
}

#[derive(Debug, Clone)]
pub struct Call {
    pub callable: Typed<Expression>,
    pub arguments: Vec<Typed<Expression>>,
}

#[derive(Debug, Clone)]
pub struct Constructor(pub Vec<(String, Typed<Expression>)>);

#[derive(Debug, Clone)]
pub struct FieldAccess {
    pub expression: Typed<Expression>,
    pub field: Spanned<parser::Ident>,
}

#[derive(Debug, Clone)]
pub struct Store {
    pub pointer: Typed<Expression>,
    pub expression: Typed<Expression>,
}

#[derive(Debug, Clone)]
pub struct Generixed {
    pub expression: Typed<Expression>,
    pub generics: Spanned<Vec<SpannedReference>>,
}

#[derive(Debug, Clone)]
pub enum Expression {
    IntegerConst(u64),
    FloatConst(f64),
    StringConst(String),
    BoolConst(bool),
    BinaryIntrinsic(Box<BinaryIntrinsic>),
    If(Box<If>),
    FieldAccess(Box<FieldAccess>),
    Constructor(Constructor),
    Addr(Box<Typed<Expression>>),
    Call(Box<Call>),
    Return(Box<Typed<Expression>>),
    Load(Box<Typed<Expression>>),
    Store(Box<Store>),
    LocalAccess(VariableId),
    GlobalAccess(declarations::Id),
    Generixed(Box<Generixed>),
    AssertType(Box<Typed<Expression>>),
    SizeOf(SpannedReference),
}

impl Expression {
    pub fn typed(self, declarations: &mut Declarations, span: Span) -> Typed<Self> {
        Typed::new(self, declarations.unresolved.create_type_ref(&span))
    }
}

#[derive(Debug, Clone)]
pub struct Typed<T> {
    pub value: T,
    pub type_ref: SpannedReference,
}

impl<T> Typed<T> {
    pub fn span(&self) -> Span {
        self.type_ref.span.clone()
    }

    pub const fn new(value: T, type_ref: SpannedReference) -> Self {
        Self { value, type_ref }
    }
}
