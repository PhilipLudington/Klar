const std = @import("std");
const Token = @import("token.zig").Token;
const types = @import("types.zig");

/// Source location span for error reporting
pub const Span = struct {
    start: usize,
    end: usize,
    line: u32,
    column: u32,

    pub fn from(token: Token) Span {
        return .{
            .start = token.loc.start,
            .end = token.loc.end,
            .line = token.loc.line,
            .column = token.loc.column,
        };
    }

    pub fn merge(a: Span, b: Span) Span {
        return .{
            .start = @min(a.start, b.start),
            .end = @max(a.end, b.end),
            .line = a.line,
            .column = a.column,
        };
    }
};

// ============================================================================
// Expressions
// ============================================================================

pub const Expr = union(enum) {
    literal: Literal,
    identifier: Identifier,
    binary: *Binary,
    unary: *Unary,
    postfix: *Postfix,
    call: *Call,
    index: *Index,
    field: *Field,
    method_call: *MethodCall,
    block: *Block,
    closure: *Closure,
    range: *Range,
    struct_literal: *StructLiteral,
    array_literal: *ArrayLiteral,
    tuple_literal: *TupleLiteral,
    type_cast: *TypeCast,
    grouped: *Grouped,
    interpolated_string: *InterpolatedString,
    enum_literal: *EnumLiteral,
    comptime_block: *ComptimeBlock,
    builtin_call: *BuiltinCall,
    unsafe_block: *UnsafeBlock,
    out_arg: *OutArg,

    pub fn span(self: Expr) Span {
        return switch (self) {
            .literal => |l| l.span,
            .identifier => |i| i.span,
            .binary => |b| b.span,
            .unary => |u| u.span,
            .postfix => |p| p.span,
            .call => |c| c.span,
            .index => |i| i.span,
            .field => |f| f.span,
            .method_call => |m| m.span,
            .block => |b| b.span,
            .closure => |c| c.span,
            .range => |r| r.span,
            .struct_literal => |s| s.span,
            .array_literal => |a| a.span,
            .tuple_literal => |t| t.span,
            .type_cast => |t| t.span,
            .grouped => |g| g.span,
            .interpolated_string => |i| i.span,
            .enum_literal => |e| e.span,
            .comptime_block => |c| c.span,
            .builtin_call => |b| b.span,
            .unsafe_block => |u| u.span,
            .out_arg => |o| o.span,
        };
    }
};

pub const Literal = struct {
    kind: Kind,
    span: Span,

    pub const Kind = union(enum) {
        int: i128,
        float: f64,
        string: []const u8,
        char: u21,
        bool_: bool,
    };
};

pub const Identifier = struct {
    name: []const u8,
    span: Span,
};

pub const Binary = struct {
    left: Expr,
    op: BinaryOp,
    right: Expr,
    span: Span,
};

pub const BinaryOp = enum {
    // Arithmetic
    add,
    sub,
    mul,
    div,
    mod,
    // Wrapping arithmetic
    add_wrap,
    sub_wrap,
    mul_wrap,
    // Saturating arithmetic
    add_sat,
    sub_sat,
    mul_sat,
    // Comparison
    eq,
    not_eq,
    lt,
    gt,
    lt_eq,
    gt_eq,
    is,
    // Logical
    and_,
    or_,
    // Bitwise
    bit_and,
    bit_or,
    bit_xor,
    shl,
    shr,
    // Null coalescing
    null_coalesce,
    // Assignment
    assign,
    add_assign,
    sub_assign,
    mul_assign,
    div_assign,
    mod_assign,

    pub fn fromToken(kind: Token.Kind) ?BinaryOp {
        return switch (kind) {
            .plus => .add,
            .minus => .sub,
            .star => .mul,
            .slash => .div,
            .percent => .mod,
            .plus_wrap => .add_wrap,
            .minus_wrap => .sub_wrap,
            .star_wrap => .mul_wrap,
            .plus_sat => .add_sat,
            .minus_sat => .sub_sat,
            .star_sat => .mul_sat,
            .eq_eq => .eq,
            .not_eq => .not_eq,
            .lt => .lt,
            .gt => .gt,
            .lt_eq => .lt_eq,
            .gt_eq => .gt_eq,
            .is => .is,
            .and_ => .and_,
            .or_ => .or_,
            .amp => .bit_and,
            .pipe => .bit_or,
            .caret => .bit_xor,
            .lt_lt => .shl,
            .gt_gt => .shr,
            .question_question => .null_coalesce,
            .eq => .assign,
            .plus_eq => .add_assign,
            .minus_eq => .sub_assign,
            .star_eq => .mul_assign,
            .slash_eq => .div_assign,
            .percent_eq => .mod_assign,
            else => null,
        };
    }
};

pub const Unary = struct {
    op: UnaryOp,
    operand: Expr,
    span: Span,
};

pub const UnaryOp = enum {
    negate,
    not,
    await_,
    ref,
    ref_mut,
    deref,

    pub fn fromToken(kind: Token.Kind) ?UnaryOp {
        return switch (kind) {
            .minus => .negate,
            .not => .not,
            .await_ => .await_,
            .amp => .ref,
            .star => .deref,
            else => null,
        };
    }
};

pub const Postfix = struct {
    operand: Expr,
    op: PostfixOp,
    span: Span,
    /// The unwrapped type, set by the checker for codegen, as on `MethodCall`.
    result_type: ?types.Type = null,
};

pub const PostfixOp = enum {
    unwrap, // ?
    force_unwrap, // !
};

pub const Call = struct {
    callee: Expr,
    args: []const Expr,
    type_args: ?[]const TypeExpr = null, // explicit type arguments for generics: func[T](args)
    span: Span,
};

pub const Index = struct {
    object: Expr,
    index: Expr,
    span: Span,
    /// What is indexed, set by the checker for codegen, as on `MethodCall`.
    object_type: ?types.Type = null,
};

pub const Field = struct {
    object: Expr,
    field_name: []const u8,
    span: Span,
};

pub const MethodCall = struct {
    object: Expr,
    method_name: []const u8,
    type_args: ?[]const TypeExpr,
    args: []const Expr,
    span: Span,
    /// The receiver's and the call's own type, set by the checker, which knows every
    /// expression's type while its scopes stand. Codegen reads them, and replaces a generic
    /// parameter by its concrete type in each monomorphized copy of the body.
    receiver_type: ?types.Type = null,
    result_type: ?types.Type = null,
};

pub const Block = struct {
    statements: []const Stmt,
    final_expr: ?Expr,
    span: Span,
};

pub const Closure = struct {
    params: []const ClosureParam,
    return_type: TypeExpr,
    body: Expr,
    span: Span,
    /// Captured variables from enclosing scope (populated by type checker).
    /// Null until capture analysis is performed.
    captures: ?[]const CapturedVar = null,
};

/// Represents a variable captured by a closure from an enclosing scope.
pub const CapturedVar = struct {
    name: []const u8,
    /// True if the captured variable is mutable (captured by reference).
    is_mutable: bool,
    /// The type of the captured variable, used for codegen.
    type_expr: TypeExpr,
};

pub const ClosureParam = struct {
    name: []const u8,
    type_: TypeExpr,
    span: Span,
};

pub const Range = struct {
    start: ?Expr,
    end: ?Expr,
    inclusive: bool,
    span: Span,
};

pub const StructLiteral = struct {
    type_name: ?TypeExpr,
    fields: []const StructFieldInit,
    spread: ?Expr,
    span: Span,
};

pub const StructFieldInit = struct {
    name: []const u8,
    value: Expr,
    span: Span,
};

/// Enum variant construction expression: EnumType::VariantName(payload) or EnumType[T]::VariantName(payload)
pub const EnumLiteral = struct {
    /// The enum type expression (may include type arguments for generics)
    enum_type: TypeExpr,
    /// The variant name being constructed
    variant_name: []const u8,
    /// The payload expression(s) - empty for unit variants, single for tuple(T), multiple for struct payloads
    payload: []const Expr,
    span: Span,
};

pub const ArrayLiteral = struct {
    elements: []const Expr,
    span: Span,
};

pub const TupleLiteral = struct {
    elements: []const Expr,
    span: Span,
};

pub const TypeCast = struct {
    expr: Expr,
    target_type: TypeExpr,
    truncating: bool, // true for .trunc[], false for .as[]
    source_is_signed: bool = true, // set by checker; default signed for safety
    span: Span,
};

pub const Grouped = struct {
    expr: Expr,
    span: Span,
};

/// Interpolated string like "Hello, {name}!"
/// Parts alternate between string segments and expressions.
pub const InterpolatedString = struct {
    parts: []const InterpolatedPart,
    span: Span,
};

pub const InterpolatedPart = union(enum) {
    string: []const u8,
    expr: Expr,
};

/// Comptime block expression: `comptime { ... }`
/// Evaluated at compile time during type checking.
pub const ComptimeBlock = struct {
    body: *Block,
    span: Span,
};

/// Unsafe block expression: `unsafe { ... }`
/// Allows unsafe operations like calling extern functions,
/// dereferencing raw pointers, etc.
pub const UnsafeBlock = struct {
    body: *Block,
    span: Span,
};

/// Out argument expression: `out identifier`
/// Used at call sites to pass a pointer to a local variable that
/// will be written to by the callee (extern function with out parameter).
pub const OutArg = struct {
    name: []const u8, // The identifier name
    span: Span,
};

/// Builtin function call: `@typeName(T)`, `@typeInfo(T)`, etc.
pub const BuiltinCall = struct {
    name: []const u8, // The builtin name without @ (e.g., "typeName")
    args: []const BuiltinArg,
    span: Span,
};

/// Argument to a builtin function - can be either a type or an expression
pub const BuiltinArg = union(enum) {
    type_arg: TypeExpr,
    expr_arg: Expr,
};

// ============================================================================
// Patterns
// ============================================================================

pub const Pattern = union(enum) {
    wildcard: Wildcard,
    literal: PatternLiteral,
    binding: Binding,
    variant: *VariantPattern,
    struct_pattern: *StructPattern,
    tuple_pattern: *TuplePattern,
    or_pattern: *OrPattern,
    guarded: *GuardedPattern,

    pub fn span(self: Pattern) Span {
        return switch (self) {
            .wildcard => |w| w.span,
            .literal => |l| l.span,
            .binding => |b| b.span,
            .variant => |v| v.span,
            .struct_pattern => |s| s.span,
            .tuple_pattern => |t| t.span,
            .or_pattern => |o| o.span,
            .guarded => |g| g.span,
        };
    }
};

pub const Wildcard = struct {
    span: Span,
};

pub const PatternLiteral = struct {
    kind: Literal.Kind,
    span: Span,
};

pub const Binding = struct {
    name: []const u8,
    mutable: bool,
    type_annotation: ?TypeExpr,
    span: Span,
};

pub const VariantPattern = struct {
    type_expr: ?TypeExpr,
    variant_name: []const u8,
    payload: ?Pattern,
    span: Span,
};

pub const StructPattern = struct {
    type_name: ?[]const u8,
    fields: []const StructFieldPattern,
    span: Span,
};

pub const StructFieldPattern = struct {
    name: []const u8,
    pattern: ?Pattern,
    span: Span,
};

pub const TuplePattern = struct {
    elements: []const Pattern,
    span: Span,
};

pub const OrPattern = struct {
    alternatives: []const Pattern,
    span: Span,
};

pub const GuardedPattern = struct {
    pattern: Pattern,
    guard: Expr,
    span: Span,
};

// ============================================================================
// Statements
// ============================================================================

pub const Stmt = union(enum) {
    let_decl: *LetDecl,
    var_decl: *VarDecl,
    assignment: *Assignment,
    expr_stmt: *ExprStmt,
    return_stmt: *ReturnStmt,
    break_stmt: *BreakStmt,
    continue_stmt: *ContinueStmt,
    for_loop: *ForLoop,
    while_loop: *WhileLoop,
    loop_stmt: *LoopStmt,
    if_stmt: *IfStmt,
    match_stmt: *MatchStmt,

    pub fn span(self: Stmt) Span {
        return switch (self) {
            .let_decl => |l| l.span,
            .var_decl => |v| v.span,
            .assignment => |a| a.span,
            .expr_stmt => |e| e.span,
            .return_stmt => |r| r.span,
            .break_stmt => |b| b.span,
            .continue_stmt => |c| c.span,
            .for_loop => |f| f.span,
            .while_loop => |w| w.span,
            .loop_stmt => |l| l.span,
            .if_stmt => |i| i.span,
            .match_stmt => |m| m.span,
        };
    }
};

pub const LetDecl = struct {
    name: []const u8,
    type_: TypeExpr,
    value: Expr,
    is_shadow: bool,
    span: Span,
};

pub const VarDecl = struct {
    name: []const u8,
    type_: TypeExpr,
    value: Expr,
    is_shadow: bool,
    span: Span,
};

pub const Assignment = struct {
    target: Expr,
    op: BinaryOp,
    value: Expr,
    span: Span,
};

pub const ExprStmt = struct {
    expr: Expr,
    span: Span,
};

pub const ReturnStmt = struct {
    value: ?Expr,
    span: Span,
};

pub const BreakStmt = struct {
    value: ?Expr,
    span: Span,
};

pub const ContinueStmt = struct {
    span: Span,
};

pub const ForLoop = struct {
    pattern: Pattern,
    iterable: Expr,
    body: *Block,
    span: Span,
};

pub const WhileLoop = struct {
    condition: Expr,
    body: *Block,
    span: Span,
};

pub const LoopStmt = struct {
    body: *Block,
    span: Span,
};

pub const IfStmt = struct {
    condition: Expr,
    then_branch: *Block,
    else_branch: ?*ElseBranch,
    span: Span,
};

pub const ElseBranch = union(enum) {
    block: *Block,
    if_stmt: *IfStmt,
};

pub const MatchStmt = struct {
    subject: Expr,
    arms: []const MatchArmStmt,
    span: Span,
};

pub const MatchArmStmt = struct {
    pattern: Pattern,
    guard: ?Expr,
    body: *Block,
    span: Span,
};

// ============================================================================
// Declarations
// ============================================================================

pub const Decl = union(enum) {
    function: *FunctionDecl,
    test_decl: *TestDecl,
    struct_decl: *StructDecl,
    enum_decl: *EnumDecl,
    trait_decl: *TraitDecl,
    impl_decl: *ImplDecl,
    type_alias: *TypeAlias,
    const_decl: *ConstDecl,
    import_decl: *ImportDecl,
    module_decl: *ModuleDecl,
    extern_type_decl: *ExternTypeDecl,
    extern_block: *ExternBlock,

    pub fn span(self: Decl) Span {
        return switch (self) {
            .function => |f| f.span,
            .test_decl => |t| t.span,
            .struct_decl => |s| s.span,
            .enum_decl => |e| e.span,
            .trait_decl => |t| t.span,
            .impl_decl => |i| i.span,
            .type_alias => |t| t.span,
            .const_decl => |c| c.span,
            .import_decl => |i| i.span,
            .module_decl => |m| m.span,
            .extern_type_decl => |e| e.span,
            .extern_block => |b| b.span,
        };
    }
};

pub const FunctionDecl = struct {
    name: []const u8,
    type_params: []const TypeParam,
    params: []const FunctionParam,
    return_type: ?TypeExpr,
    where_clause: ?[]const WhereConstraint,
    body: ?*Block,
    is_pub: bool,
    is_async: bool,
    is_comptime: bool, // true for `comptime fn` (compile-time function)
    is_unsafe: bool, // true for `unsafe fn` (unsafe function)
    is_extern: bool, // true for extern fn (C FFI function)
    is_variadic: bool, // true for variadic fn (has ... in params)
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const TestDecl = struct {
    name: []const u8,
    body: *Block,
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const FunctionParam = struct {
    name: []const u8,
    type_: TypeExpr,
    default_value: ?Expr,
    is_comptime: bool, // true for `comptime` parameter modifier
    is_out: bool, // true for `out` parameter modifier (FFI)
    span: Span,
};

pub const TypeParam = struct {
    name: []const u8,
    bounds: []const TypeExpr,
    span: Span,
};

pub const WhereConstraint = struct {
    type_param: []const u8,
    bounds: []const TypeExpr,
    span: Span,
};

pub const StructDecl = struct {
    name: []const u8,
    type_params: []const TypeParam,
    fields: []const StructField,
    traits: []const TypeExpr,
    is_pub: bool,
    is_extern: bool = false,
    is_packed: bool = false,
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const StructField = struct {
    name: []const u8,
    type_: TypeExpr,
    is_pub: bool,
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

/// External type declaration for FFI interop
/// Syntax: `extern type Name` (opaque, unknown size)
///         `extern type(N) Name` (sized, N bytes)
pub const ExternTypeDecl = struct {
    name: []const u8,
    size: ?u64, // null for opaque types, Some(N) for sized types
    is_pub: bool,
    span: Span,
};

/// External function block for FFI interop
/// Syntax: `extern { fn name(...) -> Type; ... }`
pub const ExternBlock = struct {
    functions: []const *FunctionDecl,
    span: Span,
};

pub const EnumDecl = struct {
    name: []const u8,
    type_params: []const TypeParam,
    variants: []const EnumVariant,
    is_pub: bool,
    is_extern: bool = false, // extern enum for C-compatible layout
    repr_type: ?TypeExpr = null, // Required for extern enums (e.g., i32)
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const EnumVariant = struct {
    name: []const u8,
    payload: ?VariantPayload,
    value: ?i128 = null, // Explicit discriminant value for extern enums
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const VariantPayload = union(enum) {
    tuple: []const TypeExpr,
    struct_: []const StructField,
};

/// Associated type declaration in a trait (e.g., `type Item` or `type Item: Clone`)
pub const AssociatedTypeDecl = struct {
    name: []const u8,
    bounds: []const TypeExpr, // Trait bounds (e.g., : Clone + Hash)
    default: ?TypeExpr, // Optional default type
    span: Span,
};

/// Associated type binding in an impl block (e.g., `type Item = i32`)
pub const AssociatedTypeBinding = struct {
    name: []const u8,
    value: TypeExpr,
    span: Span,
};

pub const TraitDecl = struct {
    name: []const u8,
    type_params: []const TypeParam,
    super_traits: []const TypeExpr, // Trait inheritance: trait A: B + C
    associated_types: []const AssociatedTypeDecl, // Associated type declarations
    methods: []const FunctionDecl,
    is_pub: bool,
    is_unsafe: bool, // unsafe trait - implementing requires unsafe impl
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const ImplDecl = struct {
    type_params: []const TypeParam,
    target_type: TypeExpr,
    trait_type: ?TypeExpr,
    associated_types: []const AssociatedTypeBinding, // Associated type bindings
    where_clause: ?[]const WhereConstraint,
    methods: []const FunctionDecl,
    is_unsafe: bool, // unsafe impl - required when implementing an unsafe trait
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const TypeAlias = struct {
    name: []const u8,
    type_params: []const TypeParam,
    target: TypeExpr,
    is_pub: bool,
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const ConstDecl = struct {
    name: []const u8,
    type_: ?TypeExpr,
    value: Expr,
    is_pub: bool,
    span: Span,
    meta: []const MetaAnnotation = &.{},
};

pub const ImportDecl = struct {
    path: []const []const u8,
    items: ?ImportItems,
    alias: ?[]const u8,
    span: Span,
};

pub const ImportItems = union(enum) {
    all, // import path.*
    specific: []const ImportItem,
};

pub const ImportItem = struct {
    name: []const u8,
    alias: ?[]const u8,
    span: Span,
};

pub const ModuleDecl = struct {
    path: []const []const u8,
    span: Span,
};

// ============================================================================
// Meta Annotations
// ============================================================================

pub const MetaAnnotation = union(enum) {
    intent: MetaString,
    decision: MetaString,
    tag: MetaString,
    hint: MetaString,
    deprecated: MetaString,
    pure: Span,
    module_meta: *MetaBlock,
    guide: *MetaBlock,
    related: *MetaRelated,
    group_def: *MetaGroupDef,
    group_join: MetaString,
    define: *MetaDefine,
    custom: *MetaCustom,
    require: *MetaContract,
    ensure: *MetaContract,

    pub fn span(self: MetaAnnotation) Span {
        return switch (self) {
            .intent, .decision, .tag, .hint, .deprecated, .group_join => |s| s.span,
            .pure => |span_val| span_val,
            .module_meta, .guide => |b| b.span,
            .related => |r| r.span,
            .group_def => |g| g.span,
            .define => |d| d.span,
            .custom => |c| c.span,
            .require, .ensure => |mc| mc.span,
        };
    }
};

pub const MetaString = struct {
    value: []const u8,
    span: Span,
};

pub const MetaBlock = struct {
    entries: []const MetaKeyValue,
    span: Span,
};

pub const MetaKeyValue = struct {
    key: []const u8,
    value: MetaValue,
    span: Span,
};

pub const MetaValue = union(enum) {
    string: []const u8,
    string_list: []const []const u8,
};

pub const MetaContract = struct {
    expr: Expr,
    span: Span,
};

pub const MetaRelated = struct {
    paths: []const MetaPath,
    description: ?[]const u8,
    span: Span,
};

pub const MetaPath = struct {
    segments: []const []const u8,
    span: Span,
};

pub const MetaGroupDef = struct {
    name: []const u8,
    annotations: []const MetaAnnotation,
    span: Span,
};

pub const MetaDefine = struct {
    name: []const u8,
    params: []const MetaDefineParam,
    scope: ?MetaScope,
    span: Span,
};

pub const MetaDefineParam = struct {
    name: []const u8,
    type_constraint: MetaParamType,
    span: Span,
};

pub const MetaParamType = union(enum) {
    string_type,
    path_type,
    string_union: []const []const u8,
};

pub const MetaScope = enum {
    fn_scope,
    module_scope,
    struct_scope,
    enum_scope,
    trait_scope,
    field_scope,
    variant_scope,
    test_scope,
};

pub const MetaCustom = struct {
    name: []const u8,
    args: []const MetaCustomArg,
    span: Span,
};

pub const MetaCustomArg = union(enum) {
    string: []const u8,
    path: MetaPath,
};

// ============================================================================
// Types
// ============================================================================

pub const TypeExpr = union(enum) {
    named: NamedType,
    array: *ArrayType,
    slice: *SliceType,
    tuple: *TupleType,
    optional: *OptionalType,
    result: *ResultType,
    function: *FunctionType,
    extern_function: *ExternFunctionType, // C function pointer (extern fn)
    reference: *ReferenceType,
    generic_apply: *GenericApply,
    qualified: *QualifiedType, // For Self.Item, T.Associated, etc.

    pub fn span(self: TypeExpr) Span {
        return switch (self) {
            .named => |n| n.span,
            .array => |a| a.span,
            .slice => |s| s.span,
            .tuple => |t| t.span,
            .optional => |o| o.span,
            .result => |r| r.span,
            .function => |f| f.span,
            .extern_function => |ef| ef.span,
            .reference => |r| r.span,
            .generic_apply => |g| g.span,
            .qualified => |q| q.span,
        };
    }
};

pub const NamedType = struct {
    name: []const u8,
    span: Span,
};

/// Qualified type reference like Self.Item or T.Associated
/// Used for accessing associated types through a type variable or Self
pub const QualifiedType = struct {
    base: TypeExpr, // The base type (e.g., Self, T)
    member: []const u8, // The member name (e.g., Item)
    span: Span,
};

pub const ArrayType = struct {
    element: TypeExpr,
    size: Expr,
    span: Span,
};

pub const SliceType = struct {
    element: TypeExpr,
    span: Span,
};

pub const TupleType = struct {
    elements: []const TypeExpr,
    span: Span,
};

pub const OptionalType = struct {
    inner: TypeExpr,
    span: Span,
};

pub const ResultType = struct {
    ok_type: TypeExpr,
    err_type: TypeExpr,
    span: Span,
};

pub const FunctionType = struct {
    params: []const TypeExpr,
    return_type: TypeExpr,
    span: Span,
};

/// External function type for C function pointers
/// Unlike FunctionType (closures), this is just a raw function pointer (8 bytes)
pub const ExternFunctionType = struct {
    params: []const TypeExpr,
    return_type: TypeExpr,
    span: Span,
};

pub const ReferenceType = struct {
    inner: TypeExpr,
    mutable: bool,
    span: Span,
};

pub const GenericApply = struct {
    base: TypeExpr,
    args: []const TypeExpr,
    span: Span,
};

// ============================================================================
// Top Level
// ============================================================================

pub const Module = struct {
    module_decl: ?ModuleDecl,
    imports: []const ImportDecl,
    declarations: []const Decl,
    file_meta: []const MetaAnnotation = &.{},
};

// ============================================================================
// Tests
// ============================================================================

test "Span merge" {
    const a = Span{ .start = 10, .end = 20, .line = 1, .column = 10 };
    const b = Span{ .start = 25, .end = 35, .line = 1, .column = 25 };
    const merged = Span.merge(a, b);

    try std.testing.expectEqual(@as(usize, 10), merged.start);
    try std.testing.expectEqual(@as(usize, 35), merged.end);
}

test "BinaryOp fromToken" {
    try std.testing.expectEqual(BinaryOp.add, BinaryOp.fromToken(.plus).?);
    try std.testing.expectEqual(BinaryOp.sub, BinaryOp.fromToken(.minus).?);
    try std.testing.expectEqual(BinaryOp.add_wrap, BinaryOp.fromToken(.plus_wrap).?);
    try std.testing.expect(BinaryOp.fromToken(.l_paren) == null);
}

test "UnaryOp fromToken" {
    try std.testing.expectEqual(UnaryOp.negate, UnaryOp.fromToken(.minus).?);
    try std.testing.expectEqual(UnaryOp.not, UnaryOp.fromToken(.not).?);
    try std.testing.expectEqual(UnaryOp.await_, UnaryOp.fromToken(.await_).?);
    try std.testing.expect(UnaryOp.fromToken(.plus) == null);
}

test "MetaAnnotation span - string variants" {
    const test_span = Span{ .start = 0, .end = 10, .line = 1, .column = 1 };
    const ms = MetaString{ .value = "test", .span = test_span };

    const intent: MetaAnnotation = .{ .intent = ms };
    try std.testing.expectEqual(test_span, intent.span());

    const decision: MetaAnnotation = .{ .decision = ms };
    try std.testing.expectEqual(test_span, decision.span());

    const tag: MetaAnnotation = .{ .tag = ms };
    try std.testing.expectEqual(test_span, tag.span());

    const hint_ann: MetaAnnotation = .{ .hint = ms };
    try std.testing.expectEqual(test_span, hint_ann.span());

    const dep: MetaAnnotation = .{ .deprecated = ms };
    try std.testing.expectEqual(test_span, dep.span());

    const join: MetaAnnotation = .{ .group_join = ms };
    try std.testing.expectEqual(test_span, join.span());
}

test "MetaAnnotation span - pure" {
    const test_span = Span{ .start = 5, .end = 9, .line = 2, .column = 3 };
    const pure: MetaAnnotation = .{ .pure = test_span };
    try std.testing.expectEqual(test_span, pure.span());
}

test "MetaAnnotation span - block variants" {
    const test_span = Span{ .start = 0, .end = 20, .line = 1, .column = 1 };
    var block = MetaBlock{ .entries = &.{}, .span = test_span };

    const module_ann: MetaAnnotation = .{ .module_meta = &block };
    try std.testing.expectEqual(test_span, module_ann.span());

    const guide_ann: MetaAnnotation = .{ .guide = &block };
    try std.testing.expectEqual(test_span, guide_ann.span());
}

test "MetaAnnotation span - pointer variants" {
    const test_span = Span{ .start = 10, .end = 30, .line = 3, .column = 5 };

    var related = MetaRelated{ .paths = &.{}, .description = null, .span = test_span };
    const related_ann: MetaAnnotation = .{ .related = &related };
    try std.testing.expectEqual(test_span, related_ann.span());

    var group_def = MetaGroupDef{ .name = "test", .annotations = &.{}, .span = test_span };
    const group_ann: MetaAnnotation = .{ .group_def = &group_def };
    try std.testing.expectEqual(test_span, group_ann.span());

    var define = MetaDefine{ .name = "test", .params = &.{}, .scope = null, .span = test_span };
    const define_ann: MetaAnnotation = .{ .define = &define };
    try std.testing.expectEqual(test_span, define_ann.span());

    var custom = MetaCustom{ .name = "test", .args = &.{}, .span = test_span };
    const custom_ann: MetaAnnotation = .{ .custom = &custom };
    try std.testing.expectEqual(test_span, custom_ann.span());
}

test "declaration structs have empty default meta" {
    // Verify that all declaration types default to empty meta slices
    const empty_span = Span{ .start = 0, .end = 0, .line = 0, .column = 0 };
    const empty_type = TypeExpr{ .named = .{ .name = "void", .span = empty_span } };

    // FunctionDecl
    const func = FunctionDecl{
        .name = "test",
        .type_params = &.{},
        .params = &.{},
        .return_type = null,
        .where_clause = null,
        .body = null,
        .is_pub = false,
        .is_async = false,
        .is_comptime = false,
        .is_unsafe = false,
        .is_extern = false,
        .is_variadic = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), func.meta.len);

    // StructDecl
    const s = StructDecl{
        .name = "Test",
        .type_params = &.{},
        .fields = &.{},
        .traits = &.{},
        .is_pub = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), s.meta.len);

    // StructField
    const field = StructField{
        .name = "x",
        .type_ = empty_type,
        .is_pub = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), field.meta.len);

    // EnumDecl
    const e = EnumDecl{
        .name = "Test",
        .type_params = &.{},
        .variants = &.{},
        .is_pub = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), e.meta.len);

    // TraitDecl
    const t = TraitDecl{
        .name = "Test",
        .type_params = &.{},
        .super_traits = &.{},
        .associated_types = &.{},
        .methods = &.{},
        .is_pub = false,
        .is_unsafe = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), t.meta.len);

    // ImplDecl
    const imp = ImplDecl{
        .type_params = &.{},
        .target_type = empty_type,
        .trait_type = null,
        .associated_types = &.{},
        .where_clause = null,
        .methods = &.{},
        .is_unsafe = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), imp.meta.len);

    // TypeAlias
    const ta = TypeAlias{
        .name = "Test",
        .type_params = &.{},
        .target = empty_type,
        .is_pub = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), ta.meta.len);

    // ConstDecl
    const cd = ConstDecl{
        .name = "TEST",
        .type_ = null,
        .value = .{ .literal = .{ .kind = .{ .int = 42 }, .span = empty_span } },
        .is_pub = false,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), cd.meta.len);

    // TestDecl
    var empty_block = Block{ .statements = &.{}, .final_expr = null, .span = empty_span };
    const td = TestDecl{
        .name = "test",
        .body = &empty_block,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), td.meta.len);

    // EnumVariant
    const ev = EnumVariant{
        .name = "Red",
        .payload = null,
        .span = empty_span,
    };
    try std.testing.expectEqual(@as(usize, 0), ev.meta.len);
}

test "Module has empty default file_meta" {
    const m = Module{
        .module_decl = null,
        .imports = &.{},
        .declarations = &.{},
    };
    try std.testing.expectEqual(@as(usize, 0), m.file_meta.len);
}
