use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::fmt;
use std::rc::{Rc, Weak};

#[derive(Clone, Debug)]
pub enum RispExp {
    Bool(bool),
    Symbol(String),
    Number(f64),
    List(Vec<RispExp>),
    Func(fn(&[RispExp]) -> Result<RispExp, RispErr>),
    Lambda(RispLambda),
}

impl RispExp {
    pub fn symbol(symbol: impl Into<String>) -> Self {
        Self::Symbol(symbol.into())
    }

    pub fn integer(num: impl Into<f64>) -> Self {
        Self::Number(num.into())
    }

    pub fn list(list: impl Into<Vec<Self>>) -> Self {
        Self::List(list.into())
    }
}

impl From<&RispExp> for bool {
    fn from(exp: &RispExp) -> Self {
        match exp {
            RispExp::Bool(p) => *p,
            RispExp::List(l) => !l.is_empty(),
            _ => true,
        }
    }
}

impl From<RispExp> for bool {
    fn from(exp: RispExp) -> Self {
        (&exp).into()
    }
}

#[derive(Clone, Debug)]
pub struct RispLambda {
    pub params_exp: Rc<RispExp>,
    pub body_exp: Rc<RispExp>,
    pub(crate) scope: Weak<Scope>,
}

impl fmt::Display for RispExp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RispExp::Bool(value) => write!(f, "{}", value),
            RispExp::Symbol(value) => f.write_str(value),
            RispExp::Number(value) => write!(f, "{}", value),
            RispExp::List(list) => {
                f.write_str("(")?;
                for (i, exp) in list.iter().enumerate() {
                    if i != 0 {
                        f.write_str(" ")?;
                    }
                    write!(f, "{}", exp)?;
                }
                f.write_str(")")
            }
            RispExp::Func(_) => f.write_str("Function {}"),
            RispExp::Lambda(_) => f.write_str("Lambda {}"),
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub enum RispErr {
    Reason(String),
    /// The source may be completed by appending more input.
    Incomplete(String),
}

impl fmt::Display for RispErr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Reason(message) | Self::Incomplete(message) => f.write_str(message),
        }
    }
}

impl std::error::Error for RispErr {}

pub(crate) struct Scope {
    data: RefCell<HashMap<String, RispExp>>,
    outer: Option<Rc<Self>>,
    retained: Cell<bool>,
}

#[derive(Clone)]
pub struct RispEnv {
    scope: Rc<Scope>,
    // Closures hold weak references, so storing recursive functions in a scope
    // cannot create Rc cycles. Captured local scopes survive until session end.
    captures: Rc<RefCell<Vec<Rc<Scope>>>>,
}

impl RispEnv {
    pub fn new(data: HashMap<String, RispExp>) -> Self {
        Self {
            scope: Rc::new(Scope {
                data: RefCell::new(data),
                outer: None,
                retained: Cell::new(true),
            }),
            captures: Rc::default(),
        }
    }

    pub(crate) fn lookup(&self, key: &str) -> Option<RispExp> {
        let mut scopes = Some(self.scope.as_ref());
        while let Some(scope) = scopes {
            if let Some(value) = scope.data.borrow().get(key) {
                return Some(value.clone());
            }
            scopes = scope.outer.as_deref();
        }
        None
    }

    pub(crate) fn define(&self, key: String, value: RispExp) {
        self.scope.data.borrow_mut().insert(key, value);
    }

    pub(crate) fn capture(&self) -> Weak<Scope> {
        if !self.scope.retained.replace(true) {
            self.captures.borrow_mut().push(Rc::clone(&self.scope));
        }
        Rc::downgrade(&self.scope)
    }

    pub(crate) fn child(&self, data: HashMap<String, RispExp>, parent: Rc<Scope>) -> Self {
        Self {
            scope: Rc::new(Scope {
                data: RefCell::new(data),
                outer: Some(parent),
                retained: Cell::new(false),
            }),
            captures: Rc::clone(&self.captures),
        }
    }

    pub(crate) fn scope(&self) -> Rc<Scope> {
        Rc::clone(&self.scope)
    }
}
