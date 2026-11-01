use crate::{
    ident::Ident,
    lexer::{Loc, Src},
    parser::{CallExpression, Expression, Statement},
    runtime::Runtime,
    script_type::ScriptType,
    validate::{Scope, Validator},
};

#[derive(Debug, Clone)]
pub struct Reference {
    pub name: Ident,
    pub script_type: ScriptType,
    pub loc: Loc,
}

pub(crate) struct Inspector {
    validator: Validator,
    offset: usize,
}

impl Inspector {
    pub(crate) fn new(runtime: Runtime, offset: usize) -> Self {
        let validator = Validator::new(runtime);
        Self { validator, offset }
    }

    pub(crate) fn inspect(&mut self, ast: &[Statement]) -> Option<Reference> {
        self.inspect_block(ast, self.validator.global_scope())
    }

    fn inspect_block(&mut self, ast: &[Statement], mut scope: Scope) -> Option<Reference> {
        for node in ast {
            // Recursively check if our current position (offset) is inside this statement
            if let Some(found) = self.inspect_statement(node, &scope) {
                return Some(found);
            }

            // If not, then use the validator to evaluate the statement, updating the scope for
            // subsequent statements
            let _ = self.validator.eval_single_statement(node, &mut scope);
        }

        None
    }

    fn inspect_statement(&mut self, node: &Statement, scope: &Scope) -> Option<Reference> {
        // XXX Can be more effective if Statement is Src, but probably
        // not reduce code complexity.

        match node {
            Statement::Expression(expr) => self.inspect_expr(expr, scope),
            Statement::Assignment { value, .. } => self.inspect_expr(value, scope),
            Statement::Return(expr) => expr
                .as_ref()
                .and_then(|expr| self.inspect_expr(expr, scope)),
            Statement::IfIn {
                assignee,
                value,
                body,
                else_body,
            } => {
                if let Some(reference) = self.inspect_expr(value, scope) {
                    return Some(reference);
                }

                let typ = self
                    .validator
                    .eval_expr(value, scope)
                    .map(|t| t.flatten().clone())
                    .unwrap_or(ScriptType::Unknown);
                let mut inner_scope = scope.clone();
                self.validator
                    .validate_assignment(assignee, &typ, &mut inner_scope);

                self.inspect_block(body, inner_scope).or_else(|| {
                    else_body
                        .as_ref()
                        .and_then(|body| self.inspect_block(body, scope.clone()))
                })
            }
            Statement::Condition {
                cond,
                body,
                else_body,
            } => {
                if let Some(reference) = self.inspect_expr(cond, scope) {
                    return Some(reference);
                }

                let inner_scope = self
                    .validator
                    .eval_condition_expr(cond, scope)
                    .unwrap_or_else(|_| scope.clone());

                self.inspect_block(body, inner_scope).or_else(|| {
                    else_body
                        .as_ref()
                        .and_then(|body| self.inspect_block(body, scope.clone()))
                })
            }
            Statement::Iteration {
                assignee,
                iterable,
                body,
            } => {
                if let Some(reference) = self.inspect_expr(iterable, scope) {
                    return Some(reference);
                }

                let inner_scope = self
                    .validator
                    .eval_iteration_expr(assignee, iterable, scope);

                self.inspect_block(body, inner_scope)
            }
            Statement::FunctionDefinition { prefix, name, fun } => {
                if let Some(prefix) = prefix
                    && self.is_inside(prefix.loc)
                {
                    todo!("Look up type definition")
                }

                let inner_scope = scope.capture();

                // Maybe we don't need to handle this at all, but handle the call expression
                // instead, similar to Validator...

                // XXX By inspecting the block immediately here, we don't support functions defined
                // below in the script. We would need the same type of trickery here that we have
                // inside validator. Since we're using validator, we are already doing a lot of the
                // plumbing. Maybe we simply need to traverse into the function body when called...
                //
                // However, the same call can refer to different functions, depending on where the
                // callee was called from!! This would be very useful to support!
                self.inspect_block(&fun.body, inner_scope)
            }
            _ => None,
        }
    }

    fn inspect_expr(&mut self, expr: &Src<Expression>, scope: &Scope) -> Option<Reference> {
        use Expression::*;

        if self.is_inside(expr.loc) {
            match expr.as_ref() {
                Ref(ident) => scope.lookup_local(ident).map(|src| Reference {
                    name: Ident::clone(ident),
                    script_type: src.cloned(),
                    loc: src.loc,
                }),

                Access { subject, key } => {
                    if let Some(reference) = self.inspect_expr(subject, scope) {
                        return Some(reference);
                    }

                    let subject = self
                        .validator
                        .eval_expr(subject, scope)
                        .map(Src::into_inner)
                        .unwrap_or(ScriptType::Unknown);

                    match subject {
                        ScriptType::RecInstance(rec) => {
                            return rec.params.lookup_named(key.as_ref()).map(|attr| Reference {
                                name: Ident::qualified_name(&rec.name, key.as_ref()),
                                script_type: attr.cloned(),
                                loc: attr.loc,
                            });
                        }
                        ScriptType::Tuple(tuple) => {
                            return tuple.lookup_named(key.as_ref()).map(|attr| Reference {
                                name: key.cloned(),
                                script_type: attr.cloned(),
                                loc: attr.loc,
                            });
                        }
                        _ => (),
                    }

                    // if let Some(method) = self.runtime.lookup_type_method(&subject, key) {
                    //     todo!()
                    // }

                    None
                }

                Call { subject, arguments } => self
                    .inspect_expr(subject, scope)
                    .or_else(|| self.inspect_arguments(arguments, scope)),

                String(parts) => parts.iter().find_map(|expr| self.inspect_expr(expr, scope)),

                Tuple(t) => {
                    if self.is_inside(t.loc) {
                        t.as_ref()
                            .iter()
                            .find_map(|arg| self.inspect_expr(&arg.expr, scope))
                    } else {
                        None
                    }
                }

                List(l) => l.iter().find_map(|item| self.inspect_expr(item, scope)),

                LogicAnd(lhs, rhs)
                | LogicOr(lhs, rhs)
                | Equal(lhs, rhs)
                | NotEqual(lhs, rhs)
                | LessThan(lhs, rhs)
                | GreaterThan(lhs, rhs)
                | LessOrEqual(lhs, rhs)
                | GreaterOrEqual(lhs, rhs)
                | Subtraction(lhs, rhs)
                | Addition(lhs, rhs)
                | Multiplication(lhs, rhs)
                | Division(lhs, rhs)
                | Modulo(lhs, rhs)
                | Range(lhs, rhs) => self
                    .inspect_expr(lhs, scope)
                    .or_else(|| self.inspect_expr(rhs, scope)),

                _ => None,
            }
        } else {
            None
        }
    }

    fn inspect_arguments(&mut self, args: &CallExpression, scope: &Scope) -> Option<Reference> {
        match args {
            CallExpression::Inline(src) => {
                if self.is_inside(src.loc) {
                    src.as_ref().iter().find_map(|arg|
                        // XXX Check arg.name -> Go to function definition
                        self.inspect_expr(&arg.expr, scope))
                } else {
                    None
                }
            }
            CallExpression::Destructure(src) => {
                if self.is_inside(src.loc) {
                    self.inspect_expr(src, scope)
                } else {
                    None
                }
            }
            CallExpression::DestructureImplicit(loc) => {
                if self.is_inside(*loc) {
                    todo!("return ref to 'arguments' in scope")
                } else {
                    None
                }
            }
        }
    }

    fn is_inside(&self, loc: Loc) -> bool {
        loc.contains(self.offset)
    }
}
