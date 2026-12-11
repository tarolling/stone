//! A tiny shader IR: straight-line code over 32-bit ints, floats, and bools.
//!
//! A [`Shader`] is a list of instructions, each giving at most one value, named by its index in
//! the list ([`Value`]), followed by what the shader writes out. There is no control flow but one
//! optional [`Inst::Guard`]: where its condition is false, a fragment shader discards its pixel
//! and a compute shader stops, so nothing after it runs. Every int operation wraps as SPIR-V's
//! do, but the shaders in [`shaders`](super::shaders) keep their values far from the ends of the
//! range, and the evaluator used in tests fails on any overflow, a division by zero, or a shift
//! by 32 or more, which SPIR-V leaves undefined.
//!
//! [`Builder`] makes shaders, checking each instruction's types as it is added.

/// A value, by the index of the instruction that gives it.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Value(pub u32);

/// The type of a value.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Ty {
    /// A signed 32-bit int.
    Int,
    /// A 32-bit float.
    Float,
    Bool,
}

/// The kind of shader, which decides what it may read and write.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Stage {
    /// Reads per-instance inputs and the vertex index, and writes a position and varyings.
    Vertex,
    /// Reads flat varyings and its pixel's position, and writes one color or discards.
    Fragment,
    /// Reads its invocation's position in the grid, with workgroups of this many invocations
    /// across and down, and writes buffers.
    Compute(u32, u32),
}

/// A value the system gives a shader.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Builtin {
    /// The index of the vertex in its instance, an int (vertex shaders).
    VertexIndex,
    /// The position of the pixel's center across, a float (fragment shaders).
    FragX,
    /// The position of the pixel's center down, a float (fragment shaders).
    FragY,
    /// The invocation's position across the whole grid, an int (compute shaders).
    GlobalX,
    /// The invocation's position down the whole grid, an int (compute shaders).
    GlobalY,
}

impl Builtin {
    fn ty(self) -> Ty {
        match self {
            Builtin::FragX | Builtin::FragY => Ty::Float,
            _ => Ty::Int,
        }
    }
}

/// An operation on two ints that gives an int.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum IntOp {
    Add,
    Sub,
    Mul,
    /// Division rounding toward zero.
    Div,
    /// A shift right that brings in zeros, by 0 to 31.
    ShrLogical,
    And,
}

/// A comparison of two ints.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CmpOp {
    Lt,
    Le,
    Eq,
}

/// An operation on two bools.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum LogicOp {
    And,
    Or,
}

/// An operation on two floats.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FloatOp {
    Add,
    Sub,
    Mul,
    Div,
}

/// One instruction.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Inst {
    /// An int.
    Int(i32),
    /// A float, by its bits.
    Float(u32),
    /// Component `component` (0 to 3) of the four ints at `location`: a per-instance input of a
    /// vertex shader, or a flat varying of a fragment shader.
    Input {
        location: u32,
        component: u32,
    },
    Builtin(Builtin),
    /// Int `index` of the push constants.
    Push(u32),
    /// Int `index` of the buffer at `binding`.
    Load {
        binding: u32,
        index: Value,
    },
    IntOp(IntOp, Value, Value),
    Cmp(CmpOp, Value, Value),
    Logic(LogicOp, Value, Value),
    /// `yes` where `cond` is true, else `no`, both of one type.
    Select {
        cond: Value,
        yes: Value,
        no: Value,
    },
    /// The float nearest an int.
    ToFloat(Value),
    /// A float rounded toward zero to an int.
    ToInt(Value),
    FloatOp(FloatOp, Value, Value),
    /// Stops the shader where the bool is false: a fragment shader discards its pixel, a compute
    /// shader writes nothing. It gives no value, and a shader has at most one.
    Guard(Value),
}

/// What a shader writes once every instruction ran.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Output {
    /// The vertex's position in normalized device coordinates, depth 0 (vertex shaders).
    Position { x: Value, y: Value },
    /// Four ints at `location`, which the fragment shader reads flat (vertex shaders).
    Varying { location: u32, values: [Value; 4] },
    /// The pixel's color, an int stored as an unsigned 32-bit value (fragment shaders).
    Color(Value),
    /// `value` stored as int `index` of the buffer at `binding` (compute shaders).
    Store {
        binding: u32,
        index: Value,
        value: Value,
    },
}

/// A buffer of ints a shader reads or writes, in descriptor set 0.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Buffer {
    pub binding: u32,
    pub writable: bool,
}

/// A shader.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Shader {
    pub name: &'static str,
    pub stage: Stage,
    /// How many locations of four ints the shader reads, from 0.
    pub inputs: u32,
    /// How many ints of push constants the shader reads.
    pub push: u32,
    pub buffers: Vec<Buffer>,
    pub insts: Vec<Inst>,
    pub outputs: Vec<Output>,
}

impl Shader {
    /// Returns the type of each instruction's value, or `None` for a guard.
    pub fn types(&self) -> Vec<Option<Ty>> {
        let mut types: Vec<Option<Ty>> = Vec::with_capacity(self.insts.len());
        for inst in &self.insts {
            let ty = match *inst {
                Inst::Int(_)
                | Inst::Input { .. }
                | Inst::Push(_)
                | Inst::Load { .. }
                | Inst::IntOp(..)
                | Inst::ToInt(_) => Some(Ty::Int),
                Inst::Float(_) | Inst::ToFloat(_) | Inst::FloatOp(..) => Some(Ty::Float),
                Inst::Cmp(..) | Inst::Logic(..) => Some(Ty::Bool),
                Inst::Builtin(builtin) => Some(builtin.ty()),
                Inst::Select { yes, .. } => types[yes.0 as usize],
                Inst::Guard(_) => None,
            };
            types.push(ty);
        }
        types
    }
}

/// Makes a [`Shader`], checking the types of each instruction.
pub struct Builder {
    shader: Shader,
    types: Vec<Option<Ty>>,
}

impl Builder {
    /// Starts the shader `name` for `stage`, which reads `inputs` locations of four ints, `push`
    /// ints of push constants, and `buffers`.
    pub fn new(
        name: &'static str,
        stage: Stage,
        inputs: u32,
        push: u32,
        buffers: &[Buffer],
    ) -> Builder {
        Builder {
            shader: Shader {
                name,
                stage,
                inputs,
                push,
                buffers: buffers.to_vec(),
                insts: Vec::new(),
                outputs: Vec::new(),
            },
            types: Vec::new(),
        }
    }

    /// Returns the shader.
    pub fn finish(self) -> Shader {
        self.shader
    }

    fn ty(&self, value: Value) -> Option<Ty> {
        self.types[value.0 as usize]
    }

    fn expect(&self, value: Value, ty: Ty) {
        assert_eq!(self.ty(value), Some(ty), "{}: {value:?}", self.shader.name);
    }

    fn push_inst(&mut self, inst: Inst, ty: Option<Ty>) -> Value {
        self.shader.insts.push(inst);
        self.types.push(ty);
        Value(self.shader.insts.len() as u32 - 1)
    }

    pub fn int(&mut self, value: i32) -> Value {
        self.push_inst(Inst::Int(value), Some(Ty::Int))
    }

    pub fn float(&mut self, value: f32) -> Value {
        self.push_inst(Inst::Float(value.to_bits()), Some(Ty::Float))
    }

    pub fn input(&mut self, location: u32, component: u32) -> Value {
        assert!(location < self.shader.inputs && component < 4);
        self.push_inst(
            Inst::Input {
                location,
                component,
            },
            Some(Ty::Int),
        )
    }

    /// Returns the four ints at `location`.
    pub fn inputs(&mut self, location: u32) -> [Value; 4] {
        [0, 1, 2, 3].map(|component| self.input(location, component))
    }

    pub fn builtin(&mut self, builtin: Builtin) -> Value {
        let allowed = match builtin {
            Builtin::VertexIndex => self.shader.stage == Stage::Vertex,
            Builtin::FragX | Builtin::FragY => self.shader.stage == Stage::Fragment,
            Builtin::GlobalX | Builtin::GlobalY => {
                matches!(self.shader.stage, Stage::Compute(..))
            }
        };
        assert!(allowed, "{}: {builtin:?}", self.shader.name);
        self.push_inst(Inst::Builtin(builtin), Some(builtin.ty()))
    }

    pub fn push(&mut self, index: u32) -> Value {
        assert!(index < self.shader.push);
        self.push_inst(Inst::Push(index), Some(Ty::Int))
    }

    pub fn load(&mut self, binding: u32, index: Value) -> Value {
        assert!(self.shader.buffers.iter().any(|b| b.binding == binding));
        self.expect(index, Ty::Int);
        self.push_inst(Inst::Load { binding, index }, Some(Ty::Int))
    }

    pub fn int_op(&mut self, op: IntOp, a: Value, b: Value) -> Value {
        self.expect(a, Ty::Int);
        self.expect(b, Ty::Int);
        self.push_inst(Inst::IntOp(op, a, b), Some(Ty::Int))
    }

    pub fn add(&mut self, a: Value, b: Value) -> Value {
        self.int_op(IntOp::Add, a, b)
    }

    pub fn sub(&mut self, a: Value, b: Value) -> Value {
        self.int_op(IntOp::Sub, a, b)
    }

    pub fn mul(&mut self, a: Value, b: Value) -> Value {
        self.int_op(IntOp::Mul, a, b)
    }

    pub fn div(&mut self, a: Value, b: Value) -> Value {
        self.int_op(IntOp::Div, a, b)
    }

    pub fn cmp(&mut self, op: CmpOp, a: Value, b: Value) -> Value {
        self.expect(a, Ty::Int);
        self.expect(b, Ty::Int);
        self.push_inst(Inst::Cmp(op, a, b), Some(Ty::Bool))
    }

    pub fn lt(&mut self, a: Value, b: Value) -> Value {
        self.cmp(CmpOp::Lt, a, b)
    }

    pub fn le(&mut self, a: Value, b: Value) -> Value {
        self.cmp(CmpOp::Le, a, b)
    }

    pub fn eq(&mut self, a: Value, b: Value) -> Value {
        self.cmp(CmpOp::Eq, a, b)
    }

    pub fn logic(&mut self, op: LogicOp, a: Value, b: Value) -> Value {
        self.expect(a, Ty::Bool);
        self.expect(b, Ty::Bool);
        self.push_inst(Inst::Logic(op, a, b), Some(Ty::Bool))
    }

    /// Returns whether every one of `values` is true.
    pub fn all(&mut self, values: &[Value]) -> Value {
        let mut result = values[0];
        for &value in &values[1..] {
            result = self.logic(LogicOp::And, result, value);
        }
        result
    }

    /// Returns whether any of `values` is true.
    pub fn any(&mut self, values: &[Value]) -> Value {
        let mut result = values[0];
        for &value in &values[1..] {
            result = self.logic(LogicOp::Or, result, value);
        }
        result
    }

    pub fn select(&mut self, cond: Value, yes: Value, no: Value) -> Value {
        self.expect(cond, Ty::Bool);
        let ty = self.ty(yes);
        assert!(ty.is_some() && ty == self.ty(no), "{}", self.shader.name);
        self.push_inst(Inst::Select { cond, yes, no }, ty)
    }

    pub fn to_float(&mut self, value: Value) -> Value {
        self.expect(value, Ty::Int);
        self.push_inst(Inst::ToFloat(value), Some(Ty::Float))
    }

    pub fn to_int(&mut self, value: Value) -> Value {
        self.expect(value, Ty::Float);
        self.push_inst(Inst::ToInt(value), Some(Ty::Int))
    }

    pub fn float_op(&mut self, op: FloatOp, a: Value, b: Value) -> Value {
        self.expect(a, Ty::Float);
        self.expect(b, Ty::Float);
        self.push_inst(Inst::FloatOp(op, a, b), Some(Ty::Float))
    }

    pub fn guard(&mut self, cond: Value) {
        self.expect(cond, Ty::Bool);
        assert!(
            !self
                .shader
                .insts
                .iter()
                .any(|i| matches!(i, Inst::Guard(_))),
            "{}: a second guard",
            self.shader.name
        );
        assert!(
            self.shader.stage != Stage::Vertex,
            "a vertex shader cannot stop"
        );
        self.push_inst(Inst::Guard(cond), None);
    }

    pub fn output(&mut self, output: Output) {
        let stage = self.shader.stage;
        match output {
            Output::Position { x, y } => {
                assert_eq!(stage, Stage::Vertex);
                self.expect(x, Ty::Float);
                self.expect(y, Ty::Float);
            }
            Output::Varying { values, .. } => {
                assert_eq!(stage, Stage::Vertex);
                for value in values {
                    self.expect(value, Ty::Int);
                }
            }
            Output::Color(value) => {
                assert_eq!(stage, Stage::Fragment);
                self.expect(value, Ty::Int);
            }
            Output::Store {
                binding,
                index,
                value,
            } => {
                assert!(matches!(stage, Stage::Compute(..)));
                assert!(
                    self.shader
                        .buffers
                        .iter()
                        .any(|b| b.binding == binding && b.writable)
                );
                self.expect(index, Ty::Int);
                self.expect(value, Ty::Int);
            }
        }
        self.shader.outputs.push(output);
    }
}
