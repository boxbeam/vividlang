use std::num::ParseIntError;

use interpreter_backend::{
    compile_program,
    ir::{self, *},
    type_system::{Constraint, Type},
};
use parsall::format::{Format, Whitespace};
use parsall::*;

pub struct Vivid;
impl Format for Vivid {
    type Input = str;
    type Context = ();
}

impl Whitespace for Vivid {
    type Whitespace = OpSep;
}

parsers! {
    #![format(Vivid)]

    pub OpSep { [' ', '\t', '\r'].rep_opt().silent() }
    pub Sep { [' ', '\t', '\r'].rep() }
    LB "';'" { char_filter(|c| c.is_whitespace() || c == ';').rep() }
    Comma { ','.pad() }

    Int -> ir::Expr, ParseIntError {
        @s=('0'..='9').rep().slice() => Ok(ir::Expr::Int(str::parse(s)?))
    }

    Ident -> ir::Ident {
        char_filter(|c| c.is_alphabetic()).label("ident").rep().slice().map(Into::into)
    }

    Var -> Variable {
        @name=Ident, @typ=(':', OpSep, Typ).opt().pad() => {
            let constraint = typ.map(Constraint::Concrete).unwrap_or_default();
            Variable { name, typ: constraint }
        }
    }

    Typ -> Type {
        "Int" => Type::Int;
        "Bool" => Type::Bool;
    }

    NestedExpr -> ir::Expr {
        Expr.pad().wrap("(", ")")
    }

    NegatedTerm -> ir::Expr {
        '-', OpSep, @expr=Term => ir::Expr::Neg(expr.into())
    }

    Tuple -> Vec<ir::Expr> {
        Expr.delim_by_opt(Comma).collect().pad().wrap("(", ")")
    }

    Term -> ir::Expr {
        @term=or!(NegatedTerm, NestedExpr, Int, Ident.map(ir::Expr::Var)),
        OpSep,
        @invokes=Tuple.delim_by_opt(OpSep).collect()
        => {
            let mut term = term;
            let mut invokes: Vec<_> = invokes;
            while let Some(invoke) = invokes.pop() {
                term = ir::Expr::FunctionCall { func: term.into(), args: invoke }
            }
            term
        }
    }

    CmpOp -> ir::Operation {
        ">=" => ir::Operation::Gte;
        "<=" => ir::Operation::Lte;
        "==" => ir::Operation::Eq;
        "<" => ir::Operation::Lt;
        ">" => ir::Operation::Gt;
    }

    Block -> ir::Block {
        '{', LB.opt(), @stmts=Stmt.delim_by_opt(LB).collect(), @trailing=LB.opt().slice(), '}' => {
            let mut stmts: Vec<_> = stmts;
            if !trailing.contains(";") {
                let last = stmts.pop();
                let eval = if let Some(ir::Stmt::Expr(last)) = last {
                    Some(last.into())
                } else {
                    stmts.extend(last);
                    None
                };
                ir::Block { stmts, eval }
            } else {
                ir::Block { stmts, eval: None }
            }
        }
    }

    IfStmt -> ir::Stmt {
        "if", LB, @expr=Expr, LB.opt(), @block=Block => ir::Stmt::If(expr, block)
    }

    IfElseExpr -> ir::Expr {
        "if", LB, @expr=Expr, LB.opt(), @if_case=Block, LB.opt(), "else", LB.opt(), @else_case=Block => {
            ir::Expr::IfElse(expr.into(), if_case, else_case)
        }
    }

    Cmp -> ir::Expr {
        Add.delim_by(CmpOp.pad()).reduce(|l, op, r| ir::Expr::BinOp(op, l.into(), r.into()))
    }

    Add -> ir::Expr {
        Mul.delim_by(['+', '-'].pad()).reduce(|l, op, r| {
            let op = if op == '+' {ir::Operation::Add} else {ir::Operation::Sub};
            ir::Expr::BinOp(op, l.into(), r.into())
        })
    }

    Mul -> ir::Expr {
        Term.delim_by(['*', '/'].pad()).reduce(|l, op, r| {
            let op = if op == '*' {ir::Operation::Mul} else {ir::Operation::Div};
            ir::Expr::BinOp(op, l.into(), r .into())
        })
    }

    Expr -> ir::Expr {
        IfElseExpr; ("if".not(), Cmp)
    }

    Stmt -> ir::Stmt {
        "print", Sep, @val=Expr => ir::Stmt::Print(val.into());
        "input", Sep, @name=Ident => ir::Stmt::Input(name);
        "let", Sep, @name=Ident, '='.pad(), @val=Expr => ir::Stmt::Declare(name, val);
        @name=Ident, '='.pad(), @val=Expr => ir::Stmt::Assign(name, val);
        Expr.map(ir::Stmt::Expr);
        IfStmt;
    }

    Args -> Vec<Variable> {
        (LB.opt(), Var.delim_by_opt(Comma).collect(), LB.opt()).wrap("(", ")")
    }

    ReturnType -> Constraint {
        @typ=("->", LB.opt(), Typ).opt() => typ.map(Constraint::Concrete).unwrap_or_default()
    }

    Function -> FunctionDef {
        "fn", Sep, @name=Ident, @args=Args.pad(), LB.opt(), @ret=ReturnType, LB.opt(), @body=Block => {
            let signature = FunctionSignature { ret, args: args.into() };
            FunctionDef { name, signature, body }
        }
    }

    Program -> Vec<FunctionDef> {
        LB.opt(), Function.delim_by_opt(LB).collect(), LB.opt()
    }
}

fn main() {
    let src = include_str!("../test.viv");
    let parsed = Program.try_match_full(src);
    match parsed {
        Ok(funcs) => {
            let mut vm = compile_program(funcs).unwrap();
            vm.run();
        }
        Err(err) => {
            let err = parsall::pretty::pretty(err, src);
            println!("{err}");
        }
    }
}
