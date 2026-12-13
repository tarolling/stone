//! Runs a [`Shader`] for one invocation on the processor, so tests can check what the shaders
//! draw without a GPU. Int operations fail on overflow, division by zero, and shifts by 32 or
//! more, which the shaders must never reach.

use super::shader::{Builtin, CmpOp, FloatOp, Inst, IntOp, LogicOp, Output, Shader};

/// A value of the IR.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum V {
    Int(i32),
    Float(f32),
    Bool(bool),
}

impl V {
    fn int(self) -> i32 {
        match self {
            V::Int(value) => value,
            _ => panic!("{self:?} is not an int"),
        }
    }

    fn float(self) -> f32 {
        match self {
            V::Float(value) => value,
            _ => panic!("{self:?} is not a float"),
        }
    }

    fn bool(self) -> bool {
        match self {
            V::Bool(value) => value,
            _ => panic!("{self:?} is not a bool"),
        }
    }
}

/// What the system gives one invocation.
#[derive(Clone, Copy, Debug, Default)]
pub struct System {
    pub vertex_index: i32,
    /// The pixel's center.
    pub frag: (f32, f32),
    pub global: (i32, i32),
}

/// What one invocation wrote, unless it stopped at its guard.
#[derive(Clone, Debug, Default, PartialEq)]
pub struct Written {
    pub position: Option<(f32, f32)>,
    pub varyings: Vec<(u32, [i32; 4])>,
    pub color: Option<i32>,
}

/// Runs `shader` once with `inputs` (four ints per location), `push`, and `buffers` (by
/// binding), returning what it wrote, or `None` where its guard stopped it. Stores go into
/// `buffers` directly.
pub fn run(
    shader: &Shader,
    inputs: &[[i32; 4]],
    push: &[i32],
    buffers: &mut [Vec<i32>],
    system: System,
) -> Option<Written> {
    let name = shader.name;
    let mut values: Vec<V> = Vec::with_capacity(shader.insts.len());
    let get = |values: &Vec<V>, value: super::shader::Value| values[value.0 as usize];
    for inst in &shader.insts {
        let value = match *inst {
            Inst::Int(value) => V::Int(value),
            Inst::Float(bits) => V::Float(f32::from_bits(bits)),
            Inst::Input {
                location,
                component,
            } => V::Int(inputs[location as usize][component as usize]),
            Inst::Builtin(builtin) => match builtin {
                Builtin::VertexIndex => V::Int(system.vertex_index),
                Builtin::FragX => V::Float(system.frag.0),
                Builtin::FragY => V::Float(system.frag.1),
                Builtin::GlobalX => V::Int(system.global.0),
                Builtin::GlobalY => V::Int(system.global.1),
            },
            Inst::Push(index) => V::Int(push[index as usize]),
            Inst::Load { binding, index } => {
                let index = get(&values, index).int();
                let buffer = &buffers[binding as usize];
                assert!(
                    index >= 0 && (index as usize) < buffer.len(),
                    "{name}: load {index} of {}",
                    buffer.len()
                );
                V::Int(buffer[index as usize])
            }
            Inst::IntOp(op, a, b) => {
                let (a, b) = (get(&values, a).int(), get(&values, b).int());
                let result = match op {
                    IntOp::Add => a.checked_add(b),
                    IntOp::Sub => a.checked_sub(b),
                    IntOp::Mul => a.checked_mul(b),
                    IntOp::Div => a.checked_div(b),
                    IntOp::ShrLogical => (0..32).contains(&b).then(|| ((a as u32) >> b) as i32),
                    IntOp::And => Some(a & b),
                };
                V::Int(result.unwrap_or_else(|| panic!("{name}: {op:?} of {a} and {b}")))
            }
            Inst::Cmp(op, a, b) => {
                let (a, b) = (get(&values, a).int(), get(&values, b).int());
                V::Bool(match op {
                    CmpOp::Lt => a < b,
                    CmpOp::Le => a <= b,
                    CmpOp::Eq => a == b,
                })
            }
            Inst::Logic(op, a, b) => {
                let (a, b) = (get(&values, a).bool(), get(&values, b).bool());
                V::Bool(match op {
                    LogicOp::And => a && b,
                    LogicOp::Or => a || b,
                })
            }
            Inst::Select { cond, yes, no } => {
                if get(&values, cond).bool() {
                    get(&values, yes)
                } else {
                    get(&values, no)
                }
            }
            Inst::ToFloat(value) => V::Float(get(&values, value).int() as f32),
            Inst::ToInt(value) => {
                let float = get(&values, value).float();
                assert!(float.abs() < 2.0e9, "{name}: {float} to an int");
                V::Int(float as i32)
            }
            Inst::FloatOp(op, a, b) => {
                let (a, b) = (get(&values, a).float(), get(&values, b).float());
                V::Float(match op {
                    FloatOp::Add => a + b,
                    FloatOp::Sub => a - b,
                    FloatOp::Mul => a * b,
                    FloatOp::Div => a / b,
                })
            }
            Inst::Guard(cond) => {
                if !get(&values, cond).bool() {
                    return None;
                }
                // a guard gives no value; this one is never read
                V::Bool(true)
            }
        };
        values.push(value);
    }
    let mut written = Written::default();
    for output in &shader.outputs {
        match *output {
            Output::Position { x, y } => {
                written.position = Some((get(&values, x).float(), get(&values, y).float()));
            }
            Output::Varying {
                location,
                values: varying,
            } => written
                .varyings
                .push((location, varying.map(|v| get(&values, v).int()))),
            Output::Color(value) => written.color = Some(get(&values, value).int()),
            Output::Store {
                binding,
                index,
                value,
            } => {
                let index = get(&values, index).int();
                let value = get(&values, value).int();
                let buffer = &mut buffers[binding as usize];
                assert!(
                    index >= 0 && (index as usize) < buffer.len(),
                    "{name}: store {index} of {}",
                    buffer.len()
                );
                buffer[index as usize] = value;
            }
        }
    }
    Some(written)
}
