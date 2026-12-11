//! Writes a [`Shader`] as a SPIR-V 1.0 module for Vulkan 1.0.
//!
//! A module needs only the `Shader` capability and the logical GLSL450 memory model. Ints are
//! 32-bit and signed; a fragment shader's color goes out as an unsigned int, as an image of
//! unsigned ints takes it, and a compute shader's position comes in as unsigned ints, both
//! through `OpBitcast`. Buffers are runtime arrays of ints in the `Uniform` storage class
//! decorated `BufferBlock`, the form SPIR-V 1.0 has for storage buffers, and a buffer a shader
//! only reads is `NonWritable`, which a fragment shader's buffers must be unless the device has
//! `fragmentStoresAndAtomics`. A guard becomes a selection whose false branch discards
//! (`OpKill`) or returns.

use super::shader::{
    Builtin, CmpOp, FloatOp, Inst, IntOp, LogicOp, Output, Shader, Stage, Ty, Value,
};
use std::collections::HashMap;

/// The first word of a SPIR-V module.
pub const MAGIC: u32 = 0x0723_0203;
const VERSION_1_0: u32 = 0x0001_0000;

// opcodes
const OP_MEMORY_MODEL: u16 = 14;
const OP_ENTRY_POINT: u16 = 15;
const OP_EXECUTION_MODE: u16 = 16;
const OP_CAPABILITY: u16 = 17;
const OP_TYPE_VOID: u16 = 19;
const OP_TYPE_BOOL: u16 = 20;
const OP_TYPE_INT: u16 = 21;
const OP_TYPE_FLOAT: u16 = 22;
const OP_TYPE_VECTOR: u16 = 23;
const OP_TYPE_RUNTIME_ARRAY: u16 = 29;
const OP_TYPE_STRUCT: u16 = 30;
const OP_TYPE_POINTER: u16 = 32;
const OP_TYPE_FUNCTION: u16 = 33;
const OP_CONSTANT: u16 = 43;
const OP_FUNCTION: u16 = 54;
const OP_FUNCTION_END: u16 = 56;
const OP_VARIABLE: u16 = 59;
const OP_LOAD: u16 = 61;
const OP_STORE: u16 = 62;
const OP_ACCESS_CHAIN: u16 = 65;
const OP_DECORATE: u16 = 71;
const OP_MEMBER_DECORATE: u16 = 72;
const OP_COMPOSITE_CONSTRUCT: u16 = 80;
const OP_COMPOSITE_EXTRACT: u16 = 81;
const OP_CONVERT_F_TO_S: u16 = 110;
const OP_CONVERT_S_TO_F: u16 = 111;
const OP_BITCAST: u16 = 124;
const OP_I_ADD: u16 = 128;
const OP_F_ADD: u16 = 129;
const OP_I_SUB: u16 = 130;
const OP_F_SUB: u16 = 131;
const OP_I_MUL: u16 = 132;
const OP_F_MUL: u16 = 133;
const OP_S_DIV: u16 = 135;
const OP_F_DIV: u16 = 136;
const OP_LOGICAL_OR: u16 = 166;
const OP_LOGICAL_AND: u16 = 167;
const OP_SELECT: u16 = 169;
const OP_I_EQUAL: u16 = 170;
const OP_S_LESS_THAN: u16 = 177;
const OP_S_LESS_THAN_EQUAL: u16 = 179;
const OP_SHIFT_RIGHT_LOGICAL: u16 = 194;
const OP_BITWISE_AND: u16 = 199;
const OP_SELECTION_MERGE: u16 = 247;
const OP_LABEL: u16 = 248;
const OP_BRANCH_CONDITIONAL: u16 = 250;
const OP_KILL: u16 = 252;
const OP_RETURN: u16 = 253;

// operands
const CAPABILITY_SHADER: u32 = 1;
const ADDRESSING_LOGICAL: u32 = 0;
const MEMORY_GLSL450: u32 = 1;
const MODEL_VERTEX: u32 = 0;
const MODEL_FRAGMENT: u32 = 4;
const MODEL_GL_COMPUTE: u32 = 5;
const MODE_ORIGIN_UPPER_LEFT: u32 = 7;
const MODE_LOCAL_SIZE: u32 = 17;
const CLASS_INPUT: u32 = 1;
const CLASS_UNIFORM: u32 = 2;
const CLASS_OUTPUT: u32 = 3;
const CLASS_PUSH_CONSTANT: u32 = 9;
const DECORATION_BLOCK: u32 = 2;
const DECORATION_BUFFER_BLOCK: u32 = 3;
const DECORATION_ARRAY_STRIDE: u32 = 6;
const DECORATION_BUILT_IN: u32 = 11;
const DECORATION_FLAT: u32 = 14;
const DECORATION_NON_WRITABLE: u32 = 24;
const DECORATION_LOCATION: u32 = 30;
const DECORATION_BINDING: u32 = 33;
const DECORATION_DESCRIPTOR_SET: u32 = 34;
const DECORATION_OFFSET: u32 = 35;
const BUILT_IN_POSITION: u32 = 0;
const BUILT_IN_FRAG_COORD: u32 = 15;
const BUILT_IN_GLOBAL_INVOCATION_ID: u32 = 28;
const BUILT_IN_VERTEX_INDEX: u32 = 42;

/// A type or constant, so each is declared once.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum Key {
    Void,
    Bool,
    Int,
    Uint,
    Float,
    Vec4,
    IVec4,
    UVec3,
    Main,
    Pointer(u32, u32),
    IntArray,
    /// The struct of a buffer, writable or not.
    Buffer(bool),
    /// The struct of the push constants, of so many ints.
    Push(u32),
    Int32(i32),
    Float32(u32),
}

/// A module being written.
#[derive(Default)]
struct Module {
    bound: u32,
    decorations: Vec<u32>,
    globals: Vec<u32>,
    body: Vec<u32>,
    interface: Vec<u32>,
    declared: HashMap<Key, u32>,
}

/// Appends the instruction `op` with `operands` to `out`.
fn inst(out: &mut Vec<u32>, op: u16, operands: &[u32]) {
    out.push(((operands.len() as u32 + 1) << 16) | op as u32);
    out.extend_from_slice(operands);
}

/// Returns `text` as SPIR-V's words of a literal string: its bytes, a 0, and 0s to a whole word.
fn string(text: &str) -> Vec<u32> {
    let mut bytes = text.as_bytes().to_vec();
    bytes.push(0);
    while !bytes.len().is_multiple_of(4) {
        bytes.push(0);
    }
    bytes
        .chunks(4)
        .map(|chunk| u32::from_le_bytes(chunk.try_into().unwrap()))
        .collect()
}

impl Module {
    fn id(&mut self) -> u32 {
        self.bound += 1;
        self.bound
    }

    fn decorate(&mut self, target: u32, decoration: u32, operands: &[u32]) {
        let mut all = vec![target, decoration];
        all.extend_from_slice(operands);
        inst(&mut self.decorations, OP_DECORATE, &all);
    }

    fn decorate_member(&mut self, target: u32, member: u32, decoration: u32, operand: Option<u32>) {
        let mut all = vec![target, member, decoration];
        all.extend(operand);
        inst(&mut self.decorations, OP_MEMBER_DECORATE, &all);
    }

    /// Returns the id of `key`, declaring it the first time.
    fn get(&mut self, key: Key) -> u32 {
        if let Some(&id) = self.declared.get(&key) {
            return id;
        }
        // what a type is made of is declared before it
        let operands: (u16, Vec<u32>) = match key {
            Key::Void => (OP_TYPE_VOID, vec![]),
            Key::Bool => (OP_TYPE_BOOL, vec![]),
            Key::Int => (OP_TYPE_INT, vec![32, 1]),
            Key::Uint => (OP_TYPE_INT, vec![32, 0]),
            Key::Float => (OP_TYPE_FLOAT, vec![32]),
            Key::Vec4 => (OP_TYPE_VECTOR, vec![self.get(Key::Float), 4]),
            Key::IVec4 => (OP_TYPE_VECTOR, vec![self.get(Key::Int), 4]),
            Key::UVec3 => (OP_TYPE_VECTOR, vec![self.get(Key::Uint), 3]),
            Key::Main => (OP_TYPE_FUNCTION, vec![self.get(Key::Void)]),
            Key::Pointer(class, pointee) => (OP_TYPE_POINTER, vec![class, pointee]),
            Key::IntArray => (OP_TYPE_RUNTIME_ARRAY, vec![self.get(Key::Int)]),
            Key::Buffer(_) => (OP_TYPE_STRUCT, vec![self.get(Key::IntArray)]),
            Key::Push(count) => {
                let int = self.get(Key::Int);
                (OP_TYPE_STRUCT, vec![int; count as usize])
            }
            Key::Int32(value) => (OP_CONSTANT, vec![self.get(Key::Int), value as u32]),
            Key::Float32(bits) => (OP_CONSTANT, vec![self.get(Key::Float), bits]),
        };
        let id = self.id();
        let (op, rest) = operands;
        let mut all = Vec::with_capacity(rest.len() + 1);
        if op == OP_CONSTANT {
            // result type, then the result id
            all.push(rest[0]);
            all.push(id);
            all.extend_from_slice(&rest[1..]);
        } else {
            all.push(id);
            all.extend_from_slice(&rest);
        }
        inst(&mut self.globals, op, &all);
        self.declared.insert(key, id);
        match key {
            Key::IntArray => self.decorate(id, DECORATION_ARRAY_STRIDE, &[4]),
            Key::Buffer(writable) => {
                self.decorate(id, DECORATION_BUFFER_BLOCK, &[]);
                self.decorate_member(id, 0, DECORATION_OFFSET, Some(0));
                if !writable {
                    self.decorate_member(id, 0, DECORATION_NON_WRITABLE, None);
                }
            }
            Key::Push(count) => {
                self.decorate(id, DECORATION_BLOCK, &[]);
                for member in 0..count {
                    self.decorate_member(id, member, DECORATION_OFFSET, Some(4 * member));
                }
            }
            _ => {}
        }
        id
    }

    fn int(&mut self, value: i32) -> u32 {
        self.get(Key::Int32(value))
    }

    /// Declares a variable of `pointee` in `class`, listing it as the entry point's interface
    /// if it is an input or output.
    fn variable(&mut self, class: u32, pointee: u32) -> u32 {
        let pointer = self.get(Key::Pointer(class, pointee));
        let id = self.id();
        inst(&mut self.globals, OP_VARIABLE, &[pointer, id, class]);
        if class == CLASS_INPUT || class == CLASS_OUTPUT {
            self.interface.push(id);
        }
        id
    }

    /// Appends an instruction with a result of type `ty` to the body, returning the result.
    fn op(&mut self, op: u16, ty: u32, operands: &[u32]) -> u32 {
        let id = self.id();
        let mut all = vec![ty, id];
        all.extend_from_slice(operands);
        inst(&mut self.body, op, &all);
        id
    }
}

/// Returns the words of the SPIR-V module of `shader`, whose entry point is `main`.
///
/// For example, the module of [`scale_compute`](super::shaders::scale_compute) starts with
/// [`MAGIC`], version 1.0, and declares the `GLCompute` entry point `main` with a local size of
/// 8 by 8 by 1.
pub fn module(shader: &Shader) -> Vec<u32> {
    let mut m = Module::default();
    let types = shader.types();
    let ty_id = |m: &mut Module, ty: Ty| match ty {
        Ty::Int => m.get(Key::Int),
        Ty::Float => m.get(Key::Float),
        Ty::Bool => m.get(Key::Bool),
    };
    let main = m.id();
    // inputs, each loaded once at the start of the body
    let ivec4 = m.get(Key::IVec4);
    let mut inputs = Vec::new();
    for location in 0..shader.inputs {
        let variable = m.variable(CLASS_INPUT, ivec4);
        m.decorate(variable, DECORATION_LOCATION, &[location]);
        if shader.stage == Stage::Fragment {
            m.decorate(variable, DECORATION_FLAT, &[]);
        }
        inputs.push(variable);
    }
    let push = (shader.push > 0).then(|| {
        let block = m.get(Key::Push(shader.push));
        m.variable(CLASS_PUSH_CONSTANT, block)
    });
    let mut buffers = HashMap::new();
    for buffer in &shader.buffers {
        let block = m.get(Key::Buffer(buffer.writable));
        let variable = m.variable(CLASS_UNIFORM, block);
        m.decorate(variable, DECORATION_DESCRIPTOR_SET, &[0]);
        m.decorate(variable, DECORATION_BINDING, &[buffer.binding]);
        buffers.insert(buffer.binding, variable);
    }
    let builtin = |m: &mut Module, pointee: u32, which: u32| {
        let variable = m.variable(CLASS_INPUT, pointee);
        m.decorate(variable, DECORATION_BUILT_IN, &[which]);
        variable
    };
    let uses = |wanted: &[Builtin]| {
        shader
            .insts
            .iter()
            .any(|inst| matches!(inst, Inst::Builtin(b) if wanted.contains(b)))
    };
    let int = m.get(Key::Int);
    let vertex_index =
        uses(&[Builtin::VertexIndex]).then(|| builtin(&mut m, int, BUILT_IN_VERTEX_INDEX));
    let vec4 = m.get(Key::Vec4);
    let frag_coord =
        uses(&[Builtin::FragX, Builtin::FragY]).then(|| builtin(&mut m, vec4, BUILT_IN_FRAG_COORD));
    let uvec3 = m.get(Key::UVec3);
    let global = uses(&[Builtin::GlobalX, Builtin::GlobalY])
        .then(|| builtin(&mut m, uvec3, BUILT_IN_GLOBAL_INVOCATION_ID));
    // outputs
    let mut position = None;
    let mut varyings = HashMap::new();
    let mut color = None;
    for output in &shader.outputs {
        match *output {
            Output::Position { .. } => {
                let variable = m.variable(CLASS_OUTPUT, vec4);
                m.decorate(variable, DECORATION_BUILT_IN, &[BUILT_IN_POSITION]);
                position = Some(variable);
            }
            Output::Varying { location, .. } => {
                let variable = m.variable(CLASS_OUTPUT, ivec4);
                m.decorate(variable, DECORATION_LOCATION, &[location]);
                varyings.insert(location, variable);
            }
            Output::Color(_) => {
                let uint = m.get(Key::Uint);
                let variable = m.variable(CLASS_OUTPUT, uint);
                m.decorate(variable, DECORATION_LOCATION, &[0]);
                color = Some(variable);
            }
            Output::Store { .. } => {}
        }
    }

    // the body
    let void = m.get(Key::Void);
    let main_type = m.get(Key::Main);
    let label = m.id();
    inst(&mut m.body, OP_LABEL, &[label]);
    let loaded_inputs: Vec<u32> = inputs
        .iter()
        .map(|&variable| m.op(OP_LOAD, ivec4, &[variable]))
        .collect();
    let frag = frag_coord.map(|variable| m.op(OP_LOAD, vec4, &[variable]));
    let global = global.map(|variable| m.op(OP_LOAD, uvec3, &[variable]));
    let mut ids: Vec<u32> = Vec::with_capacity(shader.insts.len());
    let id = |ids: &Vec<u32>, value: Value| ids[value.0 as usize];
    for (index, inst_) in shader.insts.iter().enumerate() {
        let result_ty = types[index].map(|ty| ty_id(&mut m, ty));
        let result = match *inst_ {
            Inst::Int(value) => m.int(value),
            Inst::Float(bits) => m.get(Key::Float32(bits)),
            Inst::Input {
                location,
                component,
            } => m.op(
                OP_COMPOSITE_EXTRACT,
                int,
                &[loaded_inputs[location as usize], component],
            ),
            Inst::Builtin(which) => match which {
                Builtin::VertexIndex => m.op(OP_LOAD, int, &[vertex_index.unwrap()]),
                Builtin::FragX | Builtin::FragY => {
                    let float = m.get(Key::Float);
                    let component = (which == Builtin::FragY) as u32;
                    m.op(OP_COMPOSITE_EXTRACT, float, &[frag.unwrap(), component])
                }
                Builtin::GlobalX | Builtin::GlobalY => {
                    let uint = m.get(Key::Uint);
                    let component = (which == Builtin::GlobalY) as u32;
                    let unsigned = m.op(OP_COMPOSITE_EXTRACT, uint, &[global.unwrap(), component]);
                    m.op(OP_BITCAST, int, &[unsigned])
                }
            },
            Inst::Push(index) => {
                let pointer = m.get(Key::Pointer(CLASS_PUSH_CONSTANT, int));
                let member = m.int(index as i32);
                let at = m.op(OP_ACCESS_CHAIN, pointer, &[push.unwrap(), member]);
                m.op(OP_LOAD, int, &[at])
            }
            Inst::Load { binding, index } => {
                let pointer = m.get(Key::Pointer(CLASS_UNIFORM, int));
                let zero = m.int(0);
                let at = m.op(
                    OP_ACCESS_CHAIN,
                    pointer,
                    &[buffers[&binding], zero, id(&ids, index)],
                );
                m.op(OP_LOAD, int, &[at])
            }
            Inst::IntOp(op, a, b) => {
                let code = match op {
                    IntOp::Add => OP_I_ADD,
                    IntOp::Sub => OP_I_SUB,
                    IntOp::Mul => OP_I_MUL,
                    IntOp::Div => OP_S_DIV,
                    IntOp::ShrLogical => OP_SHIFT_RIGHT_LOGICAL,
                    IntOp::And => OP_BITWISE_AND,
                };
                m.op(code, int, &[id(&ids, a), id(&ids, b)])
            }
            Inst::Cmp(op, a, b) => {
                let code = match op {
                    CmpOp::Lt => OP_S_LESS_THAN,
                    CmpOp::Le => OP_S_LESS_THAN_EQUAL,
                    CmpOp::Eq => OP_I_EQUAL,
                };
                let bool = m.get(Key::Bool);
                m.op(code, bool, &[id(&ids, a), id(&ids, b)])
            }
            Inst::Logic(op, a, b) => {
                let code = match op {
                    LogicOp::And => OP_LOGICAL_AND,
                    LogicOp::Or => OP_LOGICAL_OR,
                };
                let bool = m.get(Key::Bool);
                m.op(code, bool, &[id(&ids, a), id(&ids, b)])
            }
            Inst::Select { cond, yes, no } => m.op(
                OP_SELECT,
                result_ty.unwrap(),
                &[id(&ids, cond), id(&ids, yes), id(&ids, no)],
            ),
            Inst::ToFloat(value) => {
                let float = m.get(Key::Float);
                m.op(OP_CONVERT_S_TO_F, float, &[id(&ids, value)])
            }
            Inst::ToInt(value) => m.op(OP_CONVERT_F_TO_S, int, &[id(&ids, value)]),
            Inst::FloatOp(op, a, b) => {
                let code = match op {
                    FloatOp::Add => OP_F_ADD,
                    FloatOp::Sub => OP_F_SUB,
                    FloatOp::Mul => OP_F_MUL,
                    FloatOp::Div => OP_F_DIV,
                };
                let float = m.get(Key::Float);
                m.op(code, float, &[id(&ids, a), id(&ids, b)])
            }
            Inst::Guard(cond) => {
                let (go_on, stop) = (m.id(), m.id());
                inst(&mut m.body, OP_SELECTION_MERGE, &[go_on, 0]);
                inst(
                    &mut m.body,
                    OP_BRANCH_CONDITIONAL,
                    &[id(&ids, cond), go_on, stop],
                );
                inst(&mut m.body, OP_LABEL, &[stop]);
                let end = if shader.stage == Stage::Fragment {
                    OP_KILL
                } else {
                    OP_RETURN
                };
                inst(&mut m.body, end, &[]);
                inst(&mut m.body, OP_LABEL, &[go_on]);
                // a guard gives no value
                0
            }
        };
        ids.push(result);
    }
    for output in &shader.outputs {
        match *output {
            Output::Position { x, y } => {
                let zero = m.get(Key::Float32(0.0f32.to_bits()));
                let one = m.get(Key::Float32(1.0f32.to_bits()));
                let vector = m.op(
                    OP_COMPOSITE_CONSTRUCT,
                    vec4,
                    &[id(&ids, x), id(&ids, y), zero, one],
                );
                inst(&mut m.body, OP_STORE, &[position.unwrap(), vector]);
            }
            Output::Varying { location, values } => {
                let parts = values.map(|value| id(&ids, value));
                let vector = m.op(OP_COMPOSITE_CONSTRUCT, ivec4, &parts);
                inst(&mut m.body, OP_STORE, &[varyings[&location], vector]);
            }
            Output::Color(value) => {
                let uint = m.get(Key::Uint);
                let unsigned = m.op(OP_BITCAST, uint, &[id(&ids, value)]);
                inst(&mut m.body, OP_STORE, &[color.unwrap(), unsigned]);
            }
            Output::Store {
                binding,
                index,
                value,
            } => {
                let pointer = m.get(Key::Pointer(CLASS_UNIFORM, int));
                let zero = m.int(0);
                let at = m.op(
                    OP_ACCESS_CHAIN,
                    pointer,
                    &[buffers[&binding], zero, id(&ids, index)],
                );
                inst(&mut m.body, OP_STORE, &[at, id(&ids, value)]);
            }
        }
    }
    inst(&mut m.body, OP_RETURN, &[]);
    inst(&mut m.body, OP_FUNCTION_END, &[]);

    // the module, in the order SPIR-V lays sections out
    let mut words = vec![MAGIC, VERSION_1_0, 0, m.bound + 1, 0];
    inst(&mut words, OP_CAPABILITY, &[CAPABILITY_SHADER]);
    inst(
        &mut words,
        OP_MEMORY_MODEL,
        &[ADDRESSING_LOGICAL, MEMORY_GLSL450],
    );
    let model = match shader.stage {
        Stage::Vertex => MODEL_VERTEX,
        Stage::Fragment => MODEL_FRAGMENT,
        Stage::Compute(..) => MODEL_GL_COMPUTE,
    };
    let mut entry = vec![model, main];
    entry.extend(string("main"));
    entry.extend_from_slice(&m.interface);
    inst(&mut words, OP_ENTRY_POINT, &entry);
    match shader.stage {
        Stage::Fragment => inst(
            &mut words,
            OP_EXECUTION_MODE,
            &[main, MODE_ORIGIN_UPPER_LEFT],
        ),
        Stage::Compute(x, y) => inst(
            &mut words,
            OP_EXECUTION_MODE,
            &[main, MODE_LOCAL_SIZE, x, y, 1],
        ),
        Stage::Vertex => {}
    }
    words.extend_from_slice(&m.decorations);
    words.extend_from_slice(&m.globals);
    inst(&mut words, OP_FUNCTION, &[void, main, 0, main_type]);
    words.extend_from_slice(&m.body);
    words
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::codegen::gui::shaders;
    use std::path::PathBuf;
    use std::process::Command;

    /// Returns how to run `spirv-val`: from `PATH`, or else from the Vulkan SDK that
    /// `VULKAN_SDK` names, or `None`.
    fn spirv_val() -> Option<PathBuf> {
        let runs = |path: &PathBuf| {
            Command::new(path)
                .arg("--version")
                .output()
                .is_ok_and(|output| output.status.success())
        };
        let on_path = PathBuf::from("spirv-val");
        if runs(&on_path) {
            return Some(on_path);
        }
        let sdk = PathBuf::from(std::env::var_os("VULKAN_SDK")?);
        ["Bin/spirv-val.exe", "bin/spirv-val"]
            .iter()
            .map(|path| sdk.join(path))
            .find(runs)
    }

    #[test]
    fn a_module_starts_with_its_header_and_capability() {
        let words = module(&shaders::scale_compute());
        assert_eq!(&words[..3], &[MAGIC, VERSION_1_0, 0]);
        // every id is below the bound
        assert!(words[3] > 1);
        assert_eq!(&words[5..7], &[(2 << 16) | 17, CAPABILITY_SHADER]);
        let local_size = [(6 << 16) | 16, words[12], MODE_LOCAL_SIZE, 8, 8, 1];
        assert!(words.windows(6).any(|w| w == local_size), "{words:x?}");
    }

    #[test]
    fn strings_end_with_a_zero_and_fill_their_last_word() {
        assert_eq!(string("main"), [u32::from_le_bytes(*b"main"), 0]);
        assert_eq!(string("ab"), [u32::from_le_bytes([b'a', b'b', 0, 0])]);
    }

    #[test]
    fn every_shader_is_valid_spirv_for_vulkan() {
        let Some(validator) = spirv_val() else {
            eprintln!("skipped validating SPIR-V: spirv-val was not found");
            return;
        };
        let dir = std::env::temp_dir().join(format!("stone-spirv-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        for shader in shaders::all() {
            let path = dir.join(format!("{}.spv", shader.name));
            let bytes: Vec<u8> = module(&shader)
                .iter()
                .flat_map(|word| word.to_le_bytes())
                .collect();
            std::fs::write(&path, bytes).unwrap();
            let output = Command::new(&validator)
                .args(["--target-env", "vulkan1.0"])
                .arg(&path)
                .output()
                .unwrap();
            assert!(
                output.status.success(),
                "{}: {}{}",
                shader.name,
                String::from_utf8_lossy(&output.stdout),
                String::from_utf8_lossy(&output.stderr)
            );
        }
        let _ = std::fs::remove_dir_all(&dir);
    }
}
