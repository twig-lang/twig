/* NOTE-s for later:
 * - an Argument is what is passed into a function, a Parameter is the thing at
 *   the definition
 * - some stuff is "shared" between types, exprs, and modules, we use a prefix
 *   for telling which is which, T for type and M for module
 */

#[derive(Debug)]
pub enum Path {
    // name
    Atom(String),

    // path . name
    Child(Box<Self>, String),
}

/* NOTE: we don't need to worry about modules with arguments, since those are
   module expressions, which we will just avoid when dealing with this :)
     #Array(:Item type i32).t    # ERROR,
           ^~~~~~~~~~~~~~~~     <- call not allowed
*/

// [: label] value
#[derive(Debug)]
pub struct Argument {
    pub keyword: Option<String>,
    pub value: Box<Expression>,
}

#[derive(Debug)]
pub enum Pattern {
    // <id>
    Name(String),
}

// pattern = expression
#[derive(Debug)]
pub struct Case(pub Pattern, pub Box<Expression>);

#[derive(Debug)]
pub enum Operation {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Or,
    Neq,
    Lt,
    Gt,
    Leq,
    Geq,
    Xor,
    And,
    Shl,
    Shr,
    Not,
}

#[derive(Debug)]
pub enum Expression {
    InlineToplevel(Box<Toplevel>),

    // pass
    Pass,

    // recv . id
    Member {
        recv: Box<Self>,
        member: String,
    },

    // self
    Slf,

    // literals
    Int(u64),
    Float(f64),
    String(String),
    Char(char),

    Label {
        name: String,
        ty: Box<Type>,
        inner: Box<Self>,
    },

    // break [name] [= expr]
    Break {
        label: String,
        value: Box<Self>,
    },

    // # path
    FunctionRef(Path),

    Variable(Path),

    // expr as type
    Cast(Box<Self>, Box<Type>),

    Binary {
        lhs: Box<Self>,
        operator: Operation,
        rhs: Box<Self>,
    },

    // expr ( arg... )
    Call {
        callee: Box<Self>,
        arguments: Vec<Argument>,
    },

    // expr [ idx ]
    Index {
        value: Box<Self>,
        index: Box<Self>,
    },

    // match value {case},
    Match {
        value: Box<Self>,
        cases: Vec<Case>,
    },

    // defer <expr>
    Defer(Box<Self>),

    // expr ; expr (in a parenexpr)
    Sequence {
        before: Box<Self>,
        after: Box<Self>,
    },

    // while cond { body }
    While {
        condition: Box<Self>,
        body: Box<Self>,
    },

    // set lv = rv
    Set {
        left: Box<Self>,
        right: Box<Self>,
    },

    // @ expr
    Load(Box<Self>),
}

// name ty
#[derive(Debug)]
pub struct TMember {
    pub name: String,
    pub ty: Box<Type>,
}

#[derive(Debug)]
pub enum TPattern {
    Name(String),
}

#[derive(Debug)]
pub struct AnonParameter {
    pub is_label: bool,
    pub ty: Type,
}

#[derive(Debug)]
pub enum Type {
    // pass
    Pass,

    // <id>
    Named(Path),

    // fn (type...) -> type
    Function {
        arguments: Vec<AnonParameter>,
        ret: Box<Type>,
    },

    // @ [var] type
    Pointer {
        is_mutable: bool,
        item: Box<Type>,
    },

    // [ length ] type
    Array {
        length: usize,
        item: Box<Type>,
    },

    // { {member}, }
    Struct(Vec<TMember>),

    // match {pattern},
    Match(Vec<TPattern>),
}

// <mexpr>
// type <ty>
#[derive(Debug)]
pub enum MArgumentValue {
    M(MExpression),
    T(Type),
}

// [:label] value
#[derive(Debug)]
pub struct MArgument {
    pub label: Option<String>,
    pub value: Box<MArgumentValue>,
}

#[derive(Debug)]
pub enum MExpression {
    Variable(Path),
    Mod(Vec<Toplevel>),
    Call(Box<Self>, Vec<MArgument>),
    Import(Path),
}

#[derive(Debug)]
pub enum MType {
    Variable(Path),
    Call(Box<Self>, Vec<MArgument>),

    // mtype + mtype
    Join(Box<Self>, Box<Self>),

    Sig(Vec<Declaration>),
}

#[derive(Debug)]
pub enum MParameterType {
    Module(MType),
    Type,
}

#[derive(Debug)]
pub struct MParameter {
    pub is_label: bool,
    pub name: String,
    pub ty: MParameterType,
}

#[derive(Debug)]
pub enum Parameter {
    Positional {
        is_mutable: bool,
        name: String,
        ty: Type,
    },

    Keyword {
        is_mutable: bool,
        name: String,
        ty: Type,
        default: Option<Box<Expression>>,
    },

    Label {
        is_keyword: bool,
        name: String,
        ty: Type,
    },
}

#[derive(Debug)]
pub enum FunctionName {
    // name(param...) : ret
    Function {
        name: String,
        parameters: Vec<Parameter>,
    },

    // (recv) as
    Cast {
        recv: Box<Type>,
    },

    // (recv) [ param ]
    Index {
        recv: Box<Type>,
        index: Parameter,
    },

    // (recv) name(param...)
    Method {
        recv: Box<Type>,
        name: String,
        parameters: Vec<Parameter>,
    },

    // (recv) binop (param)
    Binary {
        recv: Box<Type>,
        name: Operation,
        rhs: Parameter,
    },

    // (recv) unop
    Unary {
        recv: Box<Type>,
        name: String,
    },
}

#[derive(Debug)]
pub enum Declaration {
    AbstractType(String),

    Type {
        name: String,
        ty: Box<Type>,
    },

    Value {
        is_mutable: bool,
        name: String,
        ty: Box<Type>,
    },
    Function {
        name: FunctionName,
        ty: Box<Type>,
    },

    // module name [(params...)] = mexpr
    Module {
        name: String,
        parameters: Vec<MParameter>,
        value: Box<MExpression>,
        ty: Option<Box<MType>>,
    },

    // sig name [(params...)] = mty
    Sig {
        name: String,
        parameters: Vec<MParameter>,
        value: Box<MType>,
    },

    // using <path>, a la OCaml open
    Using(Path),

    // extends <path>, a la OCaml includes
    Extends(Path),
}

#[derive(Debug)]
pub enum Toplevel {
    Decl(Declaration),

    Attribute {
        head: String,
        arguments: Vec<String>,
        child: Box<Self>,
    },

    Value {
        is_mutable: bool,
        name: String,
        ty: Option<Box<Type>>,
        val: Box<Expression>,
    },

    Function {
        name: FunctionName,
        val: Box<Expression>,
        ret: Box<Type>,
    },

    // module [(params...)] [: mtype]
    ModuleParameters {
        parameters: Vec<MParameter>,
        ty: Option<MType>,
    },
}
