use crate::hl::{self, *};
use crate::opcodes::{
    JumpOffset, Opcode, RefBytes, RefEnumConstruct, RefField, RefFloat, RefFun, RefGlobal, RefInt,
    RefString, RefType, Reg,
};
use crate::types::{
    BodyShape, CHUNK_OPS, EncodedBody, FunctionBody, HLConstant, HLEnumConstruct, HLFunction, HLNative, HLObjField,
    HLObjProto, HLType, HLTypeEnum, HLTypeFun, HLTypeObj, HLTypeVirtual, OP_NARGS, TypeRef,
    ValueTypeKind,
};
use ash_macro::load_symbol;
use byteorder::{LittleEndian, ReadBytesExt};
use num_enum::TryFromPrimitive;
use std::borrow::BorrowMut;
use std::ffi::c_void;
use std::sync::atomic::{AtomicPtr, Ordering};

use std::io::{self, BufRead, BufReader, Cursor, Read, Seek};
use std::mem;
use std::path::Path;
use std::rc::Rc;

#[load_symbol]
unsafe extern "C" {
    fn hlp_hash_gen(name: *const uchar, cache_name: bool) -> i32;
}

#[derive(Default)]
pub struct BytecodeDecoder {
    // cursor: Cursor<Vec<u8>>,
    version: usize,
    flags: u32,
    nints: u32,
    nfloats: u32,
    nstrings: u32,
    nbytes: u32,
    ntypes: u32,
    nglobals: u32,
    nnatives: u32,
    nfunctions: u32,
    nconstants: u32,
    entrypoint: u32,
    has_debug: bool,
    ndebug_files: usize,
    /// Bodies with at least this many ops are recorded for decoding by
    /// chunk; see [`chunked_body_ops`].
    chunked_ops: usize,
    decoded: DecodedBytecode,
}

impl BytecodeDecoder {
    pub fn decode(path: &Path) -> Result<DecodedBytecode, io::Error> {
        Self::decode_with_pointer_size(path, std::mem::size_of::<*const u8>())
    }

    /// Decode bytecode for the ABI that will consume its derived layouts.
    /// The bytecode retains enum parameter types, so these offsets can be
    /// recomputed for a cross target instead of inheriting the compiler host.
    pub fn decode_for_abi(
        path: &Path,
        abi: &crate::target_abi::TargetAbi,
    ) -> Result<DecodedBytecode, io::Error> {
        Self::decode_with_pointer_size(path, abi.pointer_bytes() as usize)
    }

    /// Decode bytecode held in memory: what a host loads from a bundle.
    pub fn decode_bytes(bytes: &[u8]) -> Result<DecodedBytecode, io::Error> {
        Self::decode_slice(bytes, std::mem::size_of::<*const u8>())
    }

    fn decode_with_pointer_size(
        path: &Path,
        pointer_size: usize,
    ) -> Result<DecodedBytecode, io::Error> {
        Self::decode_slice(&std::fs::read(path)?, pointer_size)
    }

    /// The whole program is in memory so that a function body can be left
    /// encoded, as a range of these bytes; see [`FunctionBody`].
    fn decode_slice(all: &[u8], pointer_size: usize) -> Result<DecodedBytecode, io::Error> {
        Self::decode_slice_chunked(all, pointer_size, chunked_body_ops())
    }

    /// [`Self::decode_slice`], recording every body of at least
    /// `chunked_ops` ops for decoding by chunk.
    pub(crate) fn decode_slice_chunked(
        all: &[u8],
        pointer_size: usize,
        chunked_ops: usize,
    ) -> Result<DecodedBytecode, io::Error> {
        let mut reader: &[u8] = all;
        let mut decoder = BytecodeDecoder {
            chunked_ops,
            ..BytecodeDecoder::default()
        };

        // Search for the magic header
        let finder = memchr::memmem::Finder::new("HLB");
        let mut header_found = false;

        loop {
            let buffer = match reader.fill_buf() {
                Ok(buf) => buf,
                Err(e) if e.kind() == io::ErrorKind::Interrupted => continue,
                Err(e) => return Err(e),
            };

            if buffer.is_empty() {
                if header_found {
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::UnexpectedEof,
                        "Unexpected end of file after finding header",
                    ));
                } else {
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::InvalidData,
                        "Could not find HashLink bytecode magic header",
                    ));
                }
            }

            if let Some(index) = finder.find(buffer) {
                reader.consume(index);
                header_found = true;
                break;
            }

            let len = buffer.len();
            // Two bytes are kept in case the magic straddles a refill; with
            // no more than that left, nothing can follow.
            if len <= 2 {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::InvalidData,
                    "Could not find HashLink bytecode magic header",
                ));
            }
            reader.consume(len - 2);
        }

        // Read the header
        match decoder.read_header(&mut reader) {
            Ok(_) => (),
            Err(e) => {
                return Err(io::Error::new(
                    e.kind(),
                    format!("Error reading header: {}", e),
                ));
            }
        }

        // Decode the rest of the file
        match decoder._decode(&mut reader, all, pointer_size) {
            Ok(decoded) => Ok(decoded),
            Err(e) => Err(std::io::Error::new(
                e.kind(),
                format!("Error decoding bytecode: {}", e),
            )),
        }
    }

    fn read_header(&mut self, r: &mut impl BufRead) -> Result<(), std::io::Error> {
        let mut magic = [0u8; 3];
        r.read_exact(&mut magic)?;
        if &magic != b"HLB" {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                "Invalid magic header",
            ));
        }

        self.version = r.read_u8()? as usize;
        if self.version <= 1 || self.version > 5 {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                "Unsupported version",
            ));
        }

        self.flags = self.read_var_u(r)?;
        self.nints = self.read_var_u(r)?;
        self.nfloats = self.read_var_u(r)?;
        self.nstrings = self.read_var_u(r)?;

        if self.version >= 5 {
            self.nbytes = self.read_var_u(r)?;
        }

        self.ntypes = self.read_var_u(r)?;
        self.nglobals = self.read_var_u(r)?;
        self.nnatives = self.read_var_u(r)?;
        self.nfunctions = self.read_var_u(r)?;

        if self.version >= 4 {
            self.nconstants = self.read_var_u(r)?;
        }

        self.entrypoint = self.read_var_u(r)?;
        self.has_debug = self.flags & 1 == 1;
        self.ndebug_files = 0;

        Ok(())
    }

    fn read_var_int(&mut self, reader: &mut impl BufRead) -> Result<i32, std::io::Error> {
        let mut read_byte = || -> Result<u8, std::io::Error> {
            let mut buffer = [0; 1];
            reader.read_exact(&mut buffer)?;
            Ok(buffer[0])
        };

        let b = read_byte()?;

        if (b & 0x80) == 0 {
            Ok((b & 0x7F) as i32)
        } else if (b & 0x40) == 0 {
            let v = (read_byte()? as u32) | (((b & 31) as u32) << 8);
            let v = v as i32;
            Ok(if (b & 0x20) == 0 { v } else { -v })
        } else {
            let c = read_byte()? as u32;
            let d = read_byte()? as u32;
            let e = read_byte()? as u32;
            let v = ((b & 31) as u32) << 24 | c << 16 | d << 8 | e;
            let v = v as i32;
            Ok(if (b & 0x20) == 0 { v } else { -v })
        }
    }
    fn read_var_u(&mut self, r: &mut impl BufRead) -> Result<u32, std::io::Error> {
        let i = self.read_var_int(r)?;
        if i < 0 {
            Err(io::Error::new(
                io::ErrorKind::InvalidData,
                format!("Got negative index '{i}' (expected >= 0)"),
            ))
        } else {
            Ok(i as u32)
        }
    }

    fn _decode(
        &mut self,
        r: &mut &[u8],
        all: &[u8],
        pointer_size: usize,
    ) -> Result<DecodedBytecode, std::io::Error> {
        self.decoded.ints = self.read_ints(r)?;
        // println!("INTS {:?}", self.decoded.ints.len());
        self.decoded.floats = self.read_floats(r)?;
        // println!("Floats {:?}", self.decoded.floats.len());
        self.decoded.strings = self.read_strings(r)?;
        // println!("Strings {:?}", self.decoded.strings.len());
        let (bytes_pos, bytes_data) = self.read_bytes(r)?;
        self.decoded.bytes_pos = bytes_pos;
        self.decoded.bytes_data = bytes_data;
        // println!("Bytes {:?}", self.decoded.bytes_pos.len());
        // println!("Has debug {}", self.has_debug);
        if self.has_debug {
            self.decoded.debug_files = self.read_debug_files(r)?;
            // println!("Debug files {:?}", self.decoded.debug_files.len());
        }

        self.decoded.types = self.read_types(r)?;
        Self::compute_enum_offsets(&mut self.decoded.types, pointer_size);
        // println!("Types {:?}", self.decoded.types.len());
        self.decoded.globals = self.read_globals(r)?;
        // println!("Globals {:?}", self.decoded.globals.len());
        self.decoded.natives = self.read_natives(r)?;
        // println!("Natives {:?}", self.decoded.natives.len());
        let (functions, mut facts) = self.read_functions(r, all)?;
        facts.finish(&self.decoded.natives);
        self.decoded.functions = functions;
        let _ = self.decoded.body_facts.set(facts);
        // println!("Functions {:?}", self.decoded.functions.len());
        self.decoded.constants = self.read_constants(r)?;
        // println!("Constants {:?}", self.decoded.constants.len());

        self.decoded.entrypoint = self.entrypoint;
        self.decoded.has_debug = self.has_debug;

        // Transfer the decode instead of cloning every opcode and type before
        // dropping the decoder. The temporary second program inflated startup
        // allocation and left allocator pages behind.
        Ok(std::mem::take(&mut self.decoded))
    }

    fn read_ints(&mut self, r: &mut impl BufRead) -> Result<Vec<i32>, std::io::Error> {
        (0..self.nints)
            .map(|_| r.read_i32::<LittleEndian>())
            .collect()
    }

    fn read_floats(&mut self, r: &mut impl BufRead) -> Result<Vec<f64>, std::io::Error> {
        (0..self.nfloats)
            .map(|_| r.read_f64::<LittleEndian>())
            .collect()
    }

    fn read_strings(&mut self, r: &mut impl BufRead) -> Result<Vec<String>, std::io::Error> {
        self._read_strings(r, self.nstrings as usize)
    }

    fn _read_strings(
        &mut self,
        r: &mut impl BufRead,
        len: usize,
    ) -> Result<Vec<String>, std::io::Error> {
        let size = r.read_i32::<LittleEndian>()? as usize;
        let mut data = vec![0u8; size];
        r.read_exact(&mut data)?;

        let mut strings = Vec::with_capacity(len);
        let mut start = 0;
        for _ in 0..len {
            let sz = self.read_var_u(r)? as usize + 1;
            if let Ok(s) = String::from_utf8(data[start..(start + sz - 1)].to_vec()) {
                strings.push(s);
            } else {
                return Err(std::io::Error::new(
                    std::io::ErrorKind::InvalidData,
                    "Invalid string",
                ));
            }
            start += sz;
        }
        Ok(strings)
    }

    fn read_string(&mut self, r: &mut impl BufRead) -> Result<Vec<u16>, std::io::Error> {
        let index = self.read_var_int(r)? as usize;
        if index >= self.nstrings.clone() as usize {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                "Invalid string index",
            ));
        }

        let string = &self.decoded.strings[index as usize];
        Ok(str_to_uchar_ptr(string))
    }

    fn read_bytes(
        &mut self,
        r: &mut impl BufRead,
    ) -> Result<(Vec<usize>, Vec<u8>), std::io::Error> {
        if self.version < 5 {
            return Ok((Vec::new(), Vec::new()));
        }

        let size = r.read_i32::<LittleEndian>()? as usize;

        let mut data = vec![0u8; size];
        r.read_exact(&mut data)?;

        let mut bytes_pos = Vec::new();
        for _ in 0..self.nbytes {
            let pos = self.read_var_u(r)? as usize;
            bytes_pos.push(pos);
        }
        Ok((bytes_pos, data))
    }

    fn read_types(&mut self, r: &mut impl BufRead) -> Result<Vec<HLType>, std::io::Error> {
        // println!("Reading types..");
        (0..self.ntypes).map(|_| self.read_type(r)).collect()
    }

    /// Compute field offsets for all HENUM constructs.
    ///
    /// The HashLink bytecode does NOT store per-field offsets. They are computed at
    /// load time from the type of each parameter, matching the venum memory layout:
    ///   offset 0: hl_type* t      (8 bytes)
    ///   offset 8: i32 index       (4 bytes)
    ///   offset 12: pad            (4 bytes)  → header = 16 bytes
    ///   offset 16...: params, each aligned to its natural alignment
    pub(crate) fn compute_enum_offsets(types: &mut [HLType], pointer_size: usize) {
        // Build a lookup: type_index → (size, alignment) for fast access.
        // Must snapshot before mutating, so collect kinds first.
        let kinds: Vec<hl::hl_type_kind> = types.iter().map(|t| t.kind).collect();

        for t in types.iter_mut() {
            if let Some(ref mut tenum) = t.tenum {
                for construct in tenum.constructs.iter_mut() {
                    let param_kinds = construct
                        .params
                        .iter()
                        .map(|p| kinds.get(p.0).copied().unwrap_or(hl::hl_type_kind_HVOID));
                    let (offsets, size) = enum_construct_layout(param_kinds, pointer_size);
                    construct.offsets = offsets;
                    construct.size = size;
                }
            }
        }
    }

    /// Returns (size_bytes, alignment_bytes) for a given HL type kind.
    fn type_size_align(kind: hl::hl_type_kind, pointer_size: usize) -> (usize, usize) {
        use crate::hl::*;
        match kind {
            hl_type_kind_HBOOL | hl_type_kind_HUI8 => (1, 1),
            hl_type_kind_HUI16 => (2, 2),
            hl_type_kind_HI32 | hl_type_kind_HF32 => (4, 4),
            hl_type_kind_HI64 | hl_type_kind_HF64 => (8, 8),
            // All remaining value kinds are pointer-like.
            _ => (pointer_size, pointer_size),
        }
    }

    fn get_type(&mut self, r: &mut impl BufRead) -> Result<TypeRef, std::io::Error> {
        let pos = self.read_var_int(r)? as usize;
        if pos >= self.ntypes as usize {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                "Invalid type index",
            ));
        }

        Ok(TypeRef(pos))
    }

    fn read_type(&mut self, r: &mut impl BufRead) -> Result<HLType, std::io::Error> {
        // `hl_type_kind` is whatever bindgen makes of the C enum — unsigned under
        // clang, signed under MSVC — so the byte widens to the alias, never to a
        // hand-picked width.
        let kind = r.read_u8()? as hl::hl_type_kind;

        let mut _type = HLType::default();

        _type.kind = kind;

        // Read type-specific data based on kind
        let type_data = match kind {
            hl::hl_type_kind_HFUN | hl::hl_type_kind_HMETHOD => {
                let fun = self.read_type_fun(r)?;
                _type.fun = Some(fun);
            }
            hl::hl_type_kind_HOBJ | hl::hl_type_kind_HSTRUCT => {
                let obj = self.read_type_obj(r)?;
                _type.obj = Some(obj);
            }
            hl::hl_type_kind_HREF | hl::hl_type_kind_HNULL | hl::hl_type_kind_HPACKED => {
                _type.tparam = Some(self.get_type(r)?);
            }
            hl::hl_type_kind_HVIRTUAL => {
                let nfields = self.read_var_u(r)?;
                let mut virt = HLTypeVirtual::default();

                unsafe {
                    let mut fields = vec![HLObjField::default(); nfields as usize];

                    for i in 0..nfields {
                        let mut name = self.read_string(r)?;
                        name.push(0); // null terminator for hash computation
                        let hashed_name = __hlp_hash_gen(name.as_ptr(), true);
                        let field = HLObjField {
                            name: String::from_utf16_lossy(&name[..name.len() - 1]),
                            type_: self.get_type(r)?,
                            hashed_name,
                        };
                        fields[i as usize] = field;
                    }
                    virt.fields = fields;
                }

                _type.virt = Some(virt);
            }
            hl::hl_type_kind_HENUM => {
                let name = self.read_string(r)?;
                let global_value_index = self.read_var_int(r)?; //as *mut *mut c_void;
                let nconstructs = self.read_var_u(r)? as i32;
                let mut _constructs = vec![HLEnumConstruct::default(); nconstructs as usize];
                for i in 0..nconstructs as usize {
                    let construct = &mut _constructs[i];
                    construct.name =
                        String::from_utf16_lossy(self.read_string(r)?.into_boxed_slice().as_ref());
                    let nparams = self.read_var_u(r)? as i32;
                    let mut _params = Vec::with_capacity(nparams as usize);
                    let mut _offsets = Vec::with_capacity(nparams as usize);
                    // HashLink format: for each param, only a type ref (no offset in bytecode).
                    // Offsets are computed after all types are loaded.
                    for _j in 0..nparams as usize {
                        let param = self.get_type(r)?;
                        _params.push(param);
                        _offsets.push(0); // placeholder; filled in by compute_enum_offsets()
                    }
                    construct.params = _params;
                    construct.offsets = _offsets;
                }
                let mut tenum = HLTypeEnum {
                    name: String::from_utf16_lossy(name.as_ref()),
                    constructs: _constructs,
                    global_value: global_value_index as u32,
                };

                _type.tenum = Some(tenum);
            }
            hl::hl_type_kind_HABSTRACT => {
                let abs_name = self.read_string(r)?;
                _type.abs_name = Some(String::from_utf16_lossy(&abs_name));
            }
            _ => {
                if kind >= hl::hl_type_kind_HLAST {
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::InvalidData,
                        "Invalid type",
                    ));
                }
            }
        };

        Ok(_type)
    }

    fn read_type_fun(&mut self, r: &mut impl BufRead) -> Result<HLTypeFun, std::io::Error> {
        let nargs = r.read_u8()? as i32;
        let mut args = Vec::with_capacity(nargs as usize);
        for _ in 0..nargs {
            args.push(self.get_type(r)?);
        }
        let ret = self.get_type(r)?;

        Ok(HLTypeFun {
            args,
            ret,
            parent: None,
            closure_type: None,
            closure: None,
        })
    }

    fn read_type_obj(&mut self, r: &mut impl BufRead) -> Result<HLTypeObj, std::io::Error> {
        let name = self.read_string(r)?.into_boxed_slice();
        let super_type_index = self.read_var_int(r)?;
        let super_ = if super_type_index < 0 {
            None
        } else {
            Some(TypeRef(super_type_index as usize))
        };
        let global_index = self.read_var_u(r)?;
        let nfields = self.read_var_u(r)? as i32;
        let nproto = self.read_var_u(r)? as i32;
        let nbindings = self.read_var_u(r)? as i32;

        let mut fields = Vec::with_capacity(nfields as usize);
        let mut proto = Vec::with_capacity(nproto as usize);
        let mut bindings = vec![0; (nbindings * 2) as usize];

        for _ in 0..nfields as usize {
            let mut fname = self.read_string(r)?;
            fname.push(0); // null terminator for hash computation
            let hash = unsafe { __hlp_hash_gen(fname.as_ptr(), true) };
            let name = String::from_utf16_lossy(&fname[..fname.len() - 1]);
            let t = self.get_type(r)?;
            fields.push(HLObjField {
                name,
                type_: t,
                hashed_name: hash,
            });
        }

        for _ in 0..nproto as usize {
            let mut pname = self.read_string(r)?;
            pname.push(0); // null terminator for hash computation
            let hash = unsafe { __hlp_hash_gen(pname.as_ptr(), true) };
            let name = String::from_utf16_lossy(&pname[..pname.len() - 1]);
            let findex = self.read_var_u(r)? as i32;
            let pindex = self.read_var_int(r)? as i32;
            proto.push(HLObjProto {
                name,
                hashed_name: hash,
                findex,
                pindex,
            });
        }

        for j in 0..nbindings as usize {
            bindings[(j << 1) as usize] = self.read_var_u(r)? as i32;
            bindings[((j << 1) | 1) as usize] = self.read_var_u(r)? as i32;
        }

        Ok(HLTypeObj {
            name: String::from_utf16_lossy(name.as_ref()),
            super_,
            fields,
            proto,
            bindings,
            global_value: global_index,
        })
    }

    fn read_globals(&mut self, r: &mut impl BufRead) -> Result<Vec<TypeRef>, std::io::Error> {
        (0..self.nglobals).map(|_| self.get_type(r)).collect()
    }

    fn read_natives(&mut self, r: &mut impl BufRead) -> Result<Vec<HLNative>, std::io::Error> {
        (0..self.nnatives)
            .map(|i| {
                let mut native = HLNative::default();
                native.lib =
                    String::from_utf16_lossy(self.read_string(r)?.into_boxed_slice().as_ref());
                native.name =
                    String::from_utf16_lossy(self.read_string(r)?.into_boxed_slice().as_ref());
                native.type_ = self.get_type(r)?;
                native.findex = self.read_var_u(r)? as i32;
                Ok(native)
            })
            .collect()
    }

    /// Every function, each body decoded once to check it and to note its
    /// [`BodyFacts`], then left encoded unless `ASH_DECODE_EAGER` is set: most
    /// of a program's functions never run, and a decoded body is several
    /// times the size of its bytes.
    fn read_functions(
        &mut self,
        r: &mut &[u8],
        all: &[u8],
    ) -> Result<(Vec<HLFunction>, BodyFacts), std::io::Error> {
        let lazy = !decode_eagerly();
        let mut funcs = Vec::with_capacity(self.nfunctions as usize);
        let mut facts = BodyFacts::default();
        for _ in 0..self.nfunctions {
            let mut fun = HLFunction::default();
            fun.type_ = self.get_type(r)?;
            fun.findex = self.read_var_u(r)? as i32;
            let nregs = self.read_var_u(r)? as usize;
            let nops = self.read_var_u(r)? as usize;
            let mut regs: Vec<TypeRef> = Vec::with_capacity(nregs);
            for _ in 0..nregs {
                regs.push(self.get_type(r)?);
            }
            fun.regs = regs;

            let at = all.len() - r.len();
            let chunked = nops >= self.chunked_ops;
            let mut chunk_at = Vec::new();
            let mut ops = Vec::with_capacity(nops);
            for i in 0..nops {
                if chunked && i % CHUNK_OPS == 0 {
                    chunk_at.push((all.len() - r.len() - at) as u32);
                }
                ops.push(self.read_opcode(r)?);
            }
            let debug_at = all.len() - r.len() - at;
            let mut debug = Vec::new();
            if self.has_debug {
                debug = self.read_debug_infos(r, nops)?;

                if self.version >= 3 {
                    // skip assigns (no need here)
                    let nassigns = self.read_var_u(r)? as usize;
                    for _ in 0..nassigns {
                        self.read_var_u(r)?;
                        self.read_var_int(r)?;
                    }
                }
            }
            let end = all.len() - r.len();
            fun.set_body(FunctionBody::decoded(ops, debug));
            facts.note(&fun);
            if lazy {
                let shape = BodyShape::of(&fun, &self.decoded.types);
                fun.set_body(FunctionBody::encoded(
                    EncodedBody {
                        bytes: all[at..end].into(),
                        nops,
                        has_debug: self.has_debug,
                        ndebug_files: self.ndebug_files,
                        debug_at,
                        chunk_at: chunk_at.into(),
                    },
                    shape,
                ));
            }
            funcs.push(fun);
        }

        Ok((funcs, facts))
    }

    #[inline]
    fn read_opcode(&mut self, r: &mut impl BufRead) -> Result<Opcode, std::io::Error> {
        let op: hl_op = r.read_u8()?.into();
        let mut extras = Vec::new();
        let mut p1 = 0;
        let mut p2 = 0;
        let mut p3 = 0;

        if op >= hl_op_OLast {
            return Err(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                "Invalid opcode",
            ));
        }

        let nargs = OP_NARGS[op as usize];

        match nargs {
            0 => {}
            1 => {
                p1 = self.read_var_int(r)? as i32;
            }
            2 => {
                p1 = self.read_var_int(r)? as i32;
                p2 = self.read_var_int(r)? as i32;
            }
            3 => {
                p1 = self.read_var_int(r)? as i32;
                p2 = self.read_var_int(r)? as i32;
                p3 = self.read_var_int(r)? as i32;
            }
            4 => {
                p1 = self.read_var_int(r)? as i32;
                p2 = self.read_var_int(r)? as i32;
                p3 = self.read_var_int(r)? as i32;
                extras.push(self.read_var_int(r)? as i32);
            }
            -1 => match op {
                hl_op_OCallN | hl_op_OCallClosure | hl_op_OCallMethod | hl_op_OCallThis
                | hl_op_OMakeEnum => {
                    p1 = self.read_var_int(r)? as i32;
                    p2 = self.read_var_int(r)? as i32;
                    p3 = r.read_u8()? as i32;

                    for i in 0..p3 as usize {
                        extras.push(self.read_var_int(r)? as i32);
                    }
                }
                hl_op_OSwitch => {
                    p1 = self.read_var_u(r)? as i32;
                    p2 = self.read_var_u(r)? as i32;

                    for i in 0..p2 as usize {
                        extras.push(self.read_var_u(r)? as i32);
                    }
                    p3 = self.read_var_u(r)? as i32;
                }
                _ => {
                    return Err(std::io::Error::new(
                        std::io::ErrorKind::InvalidData,
                        "Don't know how to process opcode",
                    ));
                }
            },
            _ => {
                let size = OP_NARGS[op as usize] - 3;

                p1 = self.read_var_int(r)?;
                p2 = self.read_var_int(r)?;
                p3 = self.read_var_int(r)?;
                for i in 0..size as usize {
                    let arg = self.read_var_int(r)?;
                    extras.push(arg);
                }
            }
        }

        Ok(match op {
            hl_op_OMov => Opcode::Mov {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OInt => Opcode::Int {
                dst: Reg(p1 as u32),
                ptr: RefInt(p2 as usize),
            },
            hl_op_OFloat => Opcode::Float {
                dst: Reg(p1 as u32),
                ptr: RefFloat(p2 as usize),
            },
            hl_op_OBool => Opcode::Bool {
                dst: Reg(p1 as u32),
                value: p2 != 0,
            },
            hl_op_OBytes => Opcode::Bytes {
                dst: Reg(p1 as u32),
                ptr: RefBytes(p2 as usize),
            },
            hl_op_OString => Opcode::String {
                dst: Reg(p1 as u32),
                ptr: RefString(p2 as usize),
            },
            hl_op_ONull => Opcode::Null {
                dst: Reg(p1 as u32),
            },
            hl_op_OAdd => Opcode::Add {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OSub => Opcode::Sub {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OMul => Opcode::Mul {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OSDiv => Opcode::SDiv {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OUDiv => Opcode::UDiv {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OSMod => Opcode::SMod {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OUMod => Opcode::UMod {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OShl => Opcode::Shl {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OSShr => Opcode::SShr {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OUShr => Opcode::UShr {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OAnd => Opcode::And {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OOr => Opcode::Or {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_OXor => Opcode::Xor {
                dst: Reg(p1 as u32),
                a: Reg(p2 as u32),
                b: Reg(p3 as u32),
            },
            hl_op_ONeg => Opcode::Neg {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_ONot => Opcode::Not {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OIncr => Opcode::Incr {
                dst: Reg(p1 as u32),
            },
            hl_op_ODecr => Opcode::Decr {
                dst: Reg(p1 as u32),
            },
            hl_op_OCall0 => Opcode::Call0 {
                dst: Reg(p1 as u32),
                fun: RefFun(p2 as usize),
            },
            hl_op_OCall1 => Opcode::Call1 {
                dst: Reg(p1 as u32),
                fun: RefFun(p2 as usize),
                arg0: Reg(p3 as u32),
            },
            hl_op_OCall2 => Opcode::Call2 {
                dst: Reg(p1 as u32),
                fun: RefFun(p2 as usize),
                arg0: Reg(p3 as u32),
                arg1: Reg(extras[0] as u32),
            },
            hl_op_OCall3 => {
                let code = Opcode::Call3 {
                    dst: Reg(p1 as u32),
                    fun: RefFun(p2 as usize),
                    arg0: Reg(p3 as u32),
                    arg1: Reg(extras[0] as u32),
                    arg2: Reg(extras[1] as u32),
                };

                unsafe {
                    std::mem::forget(extras);
                }

                code
            }
            hl_op_OCall4 => Opcode::Call4 {
                dst: Reg(p1 as u32),
                fun: RefFun(p2 as usize),
                arg0: Reg(p3 as u32),
                arg1: Reg(extras[0] as u32),
                arg2: Reg(extras[1] as u32),
                arg3: Reg(extras[2] as u32),
            },
            hl_op_OCallN => {
                let mut args = Vec::new();
                for i in 0..p3 as usize {
                    args.push(Reg(extras[i] as u32));
                }
                Opcode::CallN {
                    dst: Reg(p1 as u32),
                    fun: RefFun(p2 as usize),
                    args,
                }
            }
            hl_op_OCallMethod => {
                let mut args = Vec::new();
                for i in 0..p3 as usize {
                    args.push(Reg(extras[i] as u32));
                }
                Opcode::CallMethod {
                    dst: Reg(p1 as u32),
                    field: RefField(p2 as usize),
                    args,
                }
            }
            hl_op_OCallThis => {
                let mut args = Vec::new();
                for i in 0..p3 as usize {
                    args.push(Reg(extras[i] as u32));
                }
                Opcode::CallThis {
                    dst: Reg(p1 as u32),
                    field: RefField(p2 as usize),
                    args,
                }
            }
            hl_op_OCallClosure => {
                let mut args = Vec::new();
                for i in 0..p3 as usize {
                    args.push(Reg(extras[i] as u32));
                }
                Opcode::CallClosure {
                    dst: Reg(p1 as u32),
                    fun: Reg(p2 as u32),
                    args,
                }
            }
            hl_op_OStaticClosure => Opcode::StaticClosure {
                dst: Reg(p1 as u32),
                fun: RefFun(p2 as usize),
            },
            hl_op_OInstanceClosure => Opcode::InstanceClosure {
                dst: Reg(p1 as u32),
                fun: RefFun(p2 as usize),
                obj: Reg(p3 as u32),
            },
            hl_op_OVirtualClosure => Opcode::VirtualClosure {
                dst: Reg(p1 as u32),
                obj: Reg(p2 as u32),
                field: Reg(p3 as u32),
            },
            hl_op_OGetGlobal => Opcode::GetGlobal {
                dst: Reg(p1 as u32),
                global: RefGlobal(p2 as usize),
            },
            hl_op_OSetGlobal => Opcode::SetGlobal {
                global: RefGlobal(p1 as usize),
                src: Reg(p2 as u32),
            },
            hl_op_OField => Opcode::Field {
                dst: Reg(p1 as u32),
                obj: Reg(p2 as u32),
                field: RefField(p3 as usize),
            },
            hl_op_OSetField => Opcode::SetField {
                obj: Reg(p1 as u32),
                field: RefField(p2 as usize),
                src: Reg(p3 as u32),
            },
            hl_op_OGetThis => Opcode::GetThis {
                dst: Reg(p1 as u32),
                field: RefField(p2 as usize),
            },
            hl_op_OSetThis => Opcode::SetThis {
                field: RefField(p1 as usize),
                src: Reg(p2 as u32),
            },
            hl_op_ODynGet => Opcode::DynGet {
                dst: Reg(p1 as u32),
                obj: Reg(p2 as u32),
                field: RefString(p3 as usize),
            },
            hl_op_ODynSet => Opcode::DynSet {
                obj: Reg(p1 as u32),
                field: RefString(p2 as usize),
                src: Reg(p3 as u32),
            },
            hl_op_OJTrue => Opcode::JTrue {
                cond: Reg(p1 as u32),
                offset: p2 as JumpOffset,
            },
            hl_op_OJFalse => Opcode::JFalse {
                cond: Reg(p1 as u32),
                offset: p2 as JumpOffset,
            },
            hl_op_OJNull => Opcode::JNull {
                reg: Reg(p1 as u32),
                offset: p2 as JumpOffset,
            },
            hl_op_OJNotNull => Opcode::JNotNull {
                reg: Reg(p1 as u32),
                offset: p2 as JumpOffset,
            },
            hl_op_OJSLt => Opcode::JSLt {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJSGte => Opcode::JSGte {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJSGt => Opcode::JSGt {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJSLte => Opcode::JSLte {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJULt => Opcode::JULt {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJUGte => Opcode::JUGte {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJNotLt => Opcode::JNotLt {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJNotGte => Opcode::JNotGte {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJEq => Opcode::JEq {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJNotEq => Opcode::JNotEq {
                a: Reg(p1 as u32),
                b: Reg(p2 as u32),
                offset: p3 as JumpOffset,
            },
            hl_op_OJAlways => Opcode::JAlways {
                offset: p1 as JumpOffset,
            },
            hl_op_OToDyn => Opcode::ToDyn {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OToSFloat => Opcode::ToSFloat {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OToUFloat => Opcode::ToUFloat {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OToInt => Opcode::ToInt {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OSafeCast => Opcode::SafeCast {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OUnsafeCast => Opcode::UnsafeCast {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OToVirtual => Opcode::ToVirtual {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OLabel => Opcode::Label,
            hl_op_ORet => Opcode::Ret {
                ret: Reg(p1 as u32),
            },
            hl_op_OThrow => Opcode::Throw {
                exc: Reg(p1 as u32),
            },
            hl_op_ORethrow => Opcode::Rethrow {
                exc: Reg(p1 as u32),
            },
            hl_op_OSwitch => {
                let mut offsets = Vec::new();
                for i in 0..p2 as usize {
                    offsets.push(extras[i] as JumpOffset);
                }
                Opcode::Switch {
                    reg: Reg(p1 as u32),
                    offsets,
                    end: p3 as JumpOffset,
                }
            }
            hl_op_ONullCheck => Opcode::NullCheck {
                reg: Reg(p1 as u32),
            },
            hl_op_OTrap => Opcode::Trap {
                exc: Reg(p1 as u32),
                offset: p2 as JumpOffset,
            },
            hl_op_OEndTrap => Opcode::EndTrap {
                exc: Reg(p1 as u32),
            },
            hl_op_OGetI8 => Opcode::GetI8 {
                dst: Reg(p1 as u32),
                bytes: Reg(p2 as u32),
                index: Reg(p3 as u32),
            },
            hl_op_OGetI16 => Opcode::GetI16 {
                dst: Reg(p1 as u32),
                bytes: Reg(p2 as u32),
                index: Reg(p3 as u32),
            },
            hl_op_OGetMem => Opcode::GetMem {
                dst: Reg(p1 as u32),
                bytes: Reg(p2 as u32),
                index: Reg(p3 as u32),
            },
            hl_op_OGetArray => Opcode::GetArray {
                dst: Reg(p1 as u32),
                array: Reg(p2 as u32),
                index: Reg(p3 as u32),
            },
            hl_op_OSetI8 => Opcode::SetI8 {
                bytes: Reg(p1 as u32),
                index: Reg(p2 as u32),
                src: Reg(p3 as u32),
            },
            hl_op_OSetI16 => Opcode::SetI16 {
                bytes: Reg(p1 as u32),
                index: Reg(p2 as u32),
                src: Reg(p3 as u32),
            },
            hl_op_OSetMem => Opcode::SetMem {
                bytes: Reg(p1 as u32),
                index: Reg(p2 as u32),
                src: Reg(p3 as u32),
            },
            hl_op_OSetArray => Opcode::SetArray {
                array: Reg(p1 as u32),
                index: Reg(p2 as u32),
                src: Reg(p3 as u32),
            },
            hl_op_ONew => Opcode::New {
                dst: Reg(p1 as u32),
            },
            hl_op_OArraySize => Opcode::ArraySize {
                dst: Reg(p1 as u32),
                array: Reg(p2 as u32),
            },
            hl_op_OType => Opcode::Type {
                dst: Reg(p1 as u32),
                ty: RefType(p2 as usize),
            },
            hl_op_OGetType => Opcode::GetType {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OGetTID => Opcode::GetTID {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_ORef => Opcode::Ref {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OUnref => Opcode::Unref {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_OSetref => Opcode::Setref {
                dst: Reg(p1 as u32),
                value: Reg(p2 as u32),
            },
            hl_op_OMakeEnum => {
                let mut args = Vec::new();
                for i in 0..p3 as usize {
                    args.push(Reg(extras[i] as u32));
                }
                Opcode::MakeEnum {
                    dst: Reg(p1 as u32),
                    construct: RefEnumConstruct(p2 as usize),
                    args,
                }
            }
            hl_op_OEnumAlloc => Opcode::EnumAlloc {
                dst: Reg(p1 as u32),
                construct: RefEnumConstruct(p2 as usize),
            },
            hl_op_OEnumIndex => Opcode::EnumIndex {
                dst: Reg(p1 as u32),
                value: Reg(p2 as u32),
            },
            hl_op_OEnumField => Opcode::EnumField {
                dst: Reg(p1 as u32),
                value: Reg(p2 as u32),
                construct: RefEnumConstruct(p3 as usize),
                field: RefField(extras[0] as usize),
            },
            hl_op_OSetEnumField => Opcode::SetEnumField {
                value: Reg(p1 as u32),
                field: RefField(p2 as usize),
                src: Reg(p3 as u32),
            },
            hl_op_OAssert => Opcode::Assert,
            hl_op_ORefData => Opcode::RefData {
                dst: Reg(p1 as u32),
                src: Reg(p2 as u32),
            },
            hl_op_ORefOffset => Opcode::RefOffset {
                dst: Reg(p1 as u32),
                reg: Reg(p2 as u32),
                offset: Reg(p3 as u32),
            },
            hl_op_ONop => Opcode::Nop,
            hl_op_OPrefetch => Opcode::Prefetch {
                value: Reg(p1 as u32),
                field: RefField(p2 as usize),
                mode: p3,
            },
            hl_op_OAsm => Opcode::Asm {
                mode: p1,
                value: p2,
                reg: Reg(p3 as u32),
            },
            _ => panic!("Unknown opcode: {:?}", op),
        })
    }

    fn read_constants(&mut self, r: &mut impl BufRead) -> Result<Vec<HLConstant>, std::io::Error> {
        if self.version < 4 {
            return Ok(Vec::new());
        }

        (0..self.nconstants)
            .map(|_| {
                let mut constant = HLConstant::default();
                constant.global = self.read_var_u(r)?;
                let nfields = self.read_var_u(r)? as i32;
                let mut fields = Vec::with_capacity(nfields as usize);
                // Read fields
                for i in 0..nfields {
                    fields.push(self.read_var_u(r)? as i32);
                }
                constant.fields = fields;
                Ok(constant)
            })
            .collect()
    }

    fn read_debug_files(&mut self, r: &mut impl BufRead) -> Result<Vec<String>, std::io::Error> {
        self.ndebug_files = self.read_var_u(r)? as usize;
        self._read_strings(r, self.ndebug_files as usize)
    }

    fn read_debug_infos(&self, r: &mut impl BufRead, nops: usize) -> io::Result<Vec<i32>> {
        let mut curfile = -1;
        let mut curline = 0;
        let mut debug = Vec::with_capacity(nops * 2);
        let mut debug_infos = Vec::with_capacity(nops);
        let mut i = 0;

        while i < nops {
            let mut c = r.read_u8()? as i32;

            if c & 1 != 0 {
                c >>= 1;
                curfile = (c << 8) | (r.read_u8()? as i32);
                if curfile >= self.ndebug_files as i32 {
                    return Err(io::Error::new(
                        io::ErrorKind::InvalidData,
                        "Invalid debug file",
                    ));
                }
            } else if c & 2 != 0 {
                let delta = c >> 6;
                let mut count = (c >> 2) & 15;
                if i + (count as usize) > nops {
                    return Err(io::Error::new(io::ErrorKind::InvalidData, "Outside range"));
                }
                while count > 0 {
                    debug_infos.push((curfile, curline));
                    i += 1;
                    count -= 1;
                }
                curline += delta;
            } else if c & 4 != 0 {
                curline += c >> 3;
                debug_infos.push((curfile, curline));
                i += 1;
            } else {
                let b2 = r.read_u8()? as i32;
                let b3 = r.read_u8()? as i32;
                curline = (c >> 3) | (b2 << 5) | (b3 << 13);
                debug_infos.push((curfile, curline));
                i += 1;
            }
        }

        for (file, pos) in debug_infos {
            debug.push(file);
            debug.push(pos);
        }

        Ok(debug)
    }
}

/// `ASH_DECODE_EAGER=1` keeps every function body decoded from load, as before
/// bodies were decoded on first use; safe to run with.
fn decode_eagerly() -> bool {
    static EAGER: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *EAGER.get_or_init(|| std::env::var("ASH_DECODE_EAGER").is_ok_and(|v| v == "1"))
}

/// `ASH_DECODE_CHUNKED_OPS`: a body with at least this many ops (default
/// 2048) can be decoded a chunk at a time; safe to run with any value.
fn chunked_body_ops() -> usize {
    static OPS: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *OPS.get_or_init(|| {
        std::env::var("ASH_DECODE_CHUNKED_OPS")
            .ok()
            .and_then(|v| v.parse().ok())
            .unwrap_or(2048)
    })
}

/// A decoder for the parts of a body [`BytecodeDecoder::read_functions`]
/// left encoded. The same bytes decoded at load, so they cannot fail to now.
fn body_decoder(e: &EncodedBody) -> BytecodeDecoder {
    BytecodeDecoder {
        has_debug: e.has_debug,
        ndebug_files: e.ndebug_files,
        ..BytecodeDecoder::default()
    }
}

/// `count` ops starting `from` bytes into the body.
pub(crate) fn decode_ops(e: &EncodedBody, from: usize, count: usize) -> Vec<Opcode> {
    let mut d = body_decoder(e);
    let mut r: &[u8] = &e.bytes[from..];
    (0..count)
        .map(|_| d.read_opcode(&mut r))
        .collect::<io::Result<Vec<_>>>()
        .expect("a body that decoded at load decodes again")
}

/// Chunk `k` of a body recorded for decoding by chunk.
pub(crate) fn decode_chunk(e: &EncodedBody, k: usize) -> Box<[Opcode]> {
    let count = CHUNK_OPS.min(e.nops - k * CHUNK_OPS);
    decode_ops(e, e.chunk_at[k] as usize, count).into()
}

/// The body's `(file, line)` debug pairs, flattened.
pub(crate) fn decode_debug(e: &EncodedBody) -> Vec<i32> {
    if !e.has_debug {
        return Vec::new();
    }
    body_decoder(e)
        .read_debug_infos(&mut &e.bytes[e.debug_at..], e.nops)
        .expect("a body that decoded at load decodes again")
}

/// `ASH_DECODE_STATS=1`: how many function bodies the run decoded.
pub fn decode_report(bc: &DecodedBytecode) -> Vec<String> {
    if std::env::var_os("ASH_DECODE_STATS").is_none() {
        return Vec::new();
    }
    let mut decoded: Vec<&HLFunction> =
        bc.functions.iter().filter(|f| f.body().is_decoded()).collect();
    let ops: usize = decoded.iter().map(|f| f.ops().len()).sum();
    let read_by_chunk: Vec<&HLFunction> =
        bc.functions.iter().filter(|f| f.body().decoded_chunks() > 0).collect();
    let chunks: usize = read_by_chunk.iter().map(|f| f.body().decoded_chunks()).sum();
    let mut out = vec![format!(
        "[decode] bodies decoded {} of {} ({ops} ops); {} read by chunk ({chunks} chunks of {} ops)",
        decoded.len(),
        bc.functions.len(),
        read_by_chunk.len(),
        CHUNK_OPS
    )];
    // `=2` also names the largest decoded bodies by their first source line.
    if std::env::var("ASH_DECODE_STATS").is_ok_and(|v| v == "2") {
        decoded.sort_by_key(|f| std::cmp::Reverse(f.ops().len()));
        for f in decoded.iter().take(25) {
            let at = f
                .debug()
                .chunks(2)
                .find(|p| p[0] >= 0)
                .and_then(|p| Some((bc.debug_files.get(p[0] as usize)?, p[1])));
            let at = at.map_or(String::from("?"), |(file, line)| format!("{file}:{line}"));
            out.push(format!("[decode]   {:6} ops  findex {:5}  {at}", f.ops().len(), f.findex));
        }
    }
    out
}

#[derive(Default, Clone)]
pub struct DecodedBytecode {
    /// Helpers registered before runtime tables/caches are created. Rebuild
    /// from original input after code, type or host metadata changes.
    pub generated_helpers: Vec<crate::generated::Registered>,
    /// Allocation elision tied to the standalone Ash runtime contract. This
    /// contract cannot be exported in the ordinary HashLink bytecode format.
    pub(crate) tree_fusion_runtime: bool,
    pub ints: Vec<i32>,
    pub floats: Vec<f64>,
    pub strings: Vec<String>,
    pub bytes_pos: Vec<usize>,
    pub bytes_data: Vec<u8>,
    pub types: Vec<HLType>,
    pub globals: Vec<TypeRef>,
    pub natives: Vec<HLNative>,
    pub functions: Vec<HLFunction>,
    pub constants: Vec<HLConstant>,
    pub debug_files: Vec<String>,
    pub has_debug: bool,
    pub entrypoint: u32,
    /// Natives a host registered (`register_host_module`): `(lib, name)` to
    /// the C entry's address. An address rather than a pointer so the decode
    /// can still be shared across the tier threads.
    pub host_natives: std::collections::HashMap<(String, String), crate::native_lib::HostNative>,
    /// Classes a host registered, in registration order.
    pub host_classes: Vec<crate::host_module::HostClassEntry>,
    /// The registrations themselves, in order, so a program decoded again
    /// (a hot reload) can be given the same ones.
    pub host_modules: Vec<crate::host_module::RegisteredModule>,
    /// See [`DecodedBytecode::body_facts`].
    pub(crate) body_facts: std::sync::OnceLock<BodyFacts>,
    /// The function that sets up the classes a reload adds, which the
    /// interpreter runs once after the reload (`reload::init`).
    pub reload_init: Option<usize>,
}

/// What every function body says that a whole-program question needs,
/// gathered as the bodies are decoded so that answering it does not need
/// every body.
#[derive(Debug, Default, Clone)]
pub struct BodyFacts {
    /// Every findex a call or a static closure names.
    pub called: std::collections::HashSet<usize>,
    /// Every type index a `New` allocates.
    pub instantiated: std::collections::HashSet<usize>,
    /// Every function that reads the call stack: calls one of the natives
    /// that return it, directly or through the functions it calls.
    pub stack_readers: std::collections::HashSet<usize>,
    /// How many call sites and static closures name each function, for the bodies that are AIR.
    pub call_sites: std::collections::HashMap<usize, u32>,
    /// Static calls `(caller, callee)` noted since the last `finish`.
    calls: Vec<(u32, u32)>,
}

impl BodyFacts {
    /// Fold the calls noted since the last call into `stack_readers`.
    pub(crate) fn finish(&mut self, natives: &[HLNative]) {
        let mut callers: std::collections::HashMap<u32, Vec<u32>> = Default::default();
        for (caller, callee) in std::mem::take(&mut self.calls) {
            callers.entry(callee).or_default().push(caller);
        }
        let mut work: Vec<u32> = natives
            .iter()
            .filter(|n| {
                matches!(
                    n.name.as_str(),
                    "call_stack_raw" | "exception_stack_raw" | "call_stack" | "exception_stack"
                )
            })
            .map(|n| n.findex as u32)
            .chain(self.stack_readers.iter().map(|&f| f as u32))
            .collect();
        while let Some(f) = work.pop() {
            for &caller in callers.get(&f).into_iter().flatten() {
                if self.stack_readers.insert(caller as usize) {
                    work.push(caller);
                }
            }
        }
    }

    /// What an AIR body of function `findex` says: its calls, static closures and allocations.
    pub fn note_air(&mut self, findex: usize, f: &air::v2::Function) {
        use air::v2::Instr;
        for block in &f.blocks {
            for i in &block.instrs {
                match i {
                    Instr::Call { fun, .. } | Instr::StaticClosure { fun, .. } => {
                        self.called.insert(*fun);
                        self.calls.push((findex as u32, *fun as u32));
                        *self.call_sites.entry(*fun).or_insert(0) += 1;
                    }
                    Instr::New { dst } => {
                        self.instantiated.insert(f.value_ty(*dst).0 as usize);
                    }
                    _ => {}
                }
            }
        }
    }

    pub(crate) fn note(&mut self, f: &HLFunction) {
        for op in f.ops() {
            match op {
                Opcode::Call0 { fun, .. }
                | Opcode::Call1 { fun, .. }
                | Opcode::Call2 { fun, .. }
                | Opcode::Call3 { fun, .. }
                | Opcode::Call4 { fun, .. }
                | Opcode::CallN { fun, .. } => {
                    self.called.insert(fun.0);
                    self.calls.push((f.findex as u32, fun.0 as u32));
                }
                Opcode::StaticClosure { fun, .. } => {
                    self.called.insert(fun.0);
                }
                Opcode::New { dst } => {
                    if let Some(t) = f.regs.get(dst.0 as usize) {
                        self.instantiated.insert(t.0);
                    }
                }
                _ => {}
            }
        }
    }
}

/// HashLink's field hash of `name`, the one the decoder stores for every
/// field and proto and the one compiled code looks fields up by.
pub fn field_hash(name: &str) -> i32 {
    let mut utf16 = str_to_uchar_ptr(name);
    utf16.push(0);
    unsafe { __hlp_hash_gen(utf16.as_ptr(), true) }
}

/// Works out what a type table built in memory lacks, as the decoder does for a file's: the hash
/// of each field name and method name, and the layout of each enum constructor. The hashes are
/// the runtime's, so this runs once the runtime is up.
pub fn finish_types(types: &mut [HLType]) {
    for t in types.iter_mut() {
        if let Some(obj) = t.obj.as_mut() {
            for f in &mut obj.fields {
                f.hashed_name = field_hash(&f.name);
            }
            for p in &mut obj.proto {
                p.hashed_name = field_hash(&p.name);
            }
        }
        if let Some(virt) = t.virt.as_mut() {
            for f in &mut virt.fields {
                f.hashed_name = field_hash(&f.name);
            }
        }
    }
    BytecodeDecoder::compute_enum_offsets(types, std::mem::size_of::<usize>());
}

impl DecodedBytecode {
    /// findex -> "Class.method" for every function a type names.
    ///
    /// A function does not carry its own name: `HLFunction::field_name` is set
    /// only where the reader can attribute it directly, so most functions
    /// render as `Fun_<findex>`. The names live on the types -- every `obj`
    /// lists its protos (method name + findex) and its bindings (field index +
    /// findex) -- so one pass over the type table recovers them.
    pub fn method_names(&self) -> std::collections::HashMap<usize, String> {
        let mut names = std::collections::HashMap::new();
        for ty in &self.types {
            let Some(obj) = ty.obj.as_ref() else { continue };
            for proto in &obj.proto {
                if proto.findex >= 0 {
                    names.insert(proto.findex as usize, format!("{}.{}", obj.name, proto.name));
                }
            }
            // Bindings are (field index, findex) pairs -- how a class's STATIC
            // functions are named, which is most of what a Haxe stack trace
            // shows. The index counts from the top of the inheritance chain,
            // not from this type's own fields: `$NullAcc` binds field 6 while
            // owning only two, because its parent contributes the first five.
            let inherited = self.inherited_field_count(obj);
            let (pairs, _) = obj.bindings.as_chunks::<2>();
            for &[field_idx, findex] in pairs {
                if findex < 0 {
                    continue;
                }
                let own = usize::try_from(field_idx)
                    .ok()
                    .and_then(|i| i.checked_sub(inherited));
                if let Some(field) = own.and_then(|i| obj.fields.get(i)) {
                    // `$Name` is HashLink's own marker for a class's statics
                    // type; upstream traces read `Name.method`.
                    let owner = obj.name.strip_prefix('$').unwrap_or(&obj.name);
                    names
                        .entry(findex as usize)
                        .or_insert_with(|| format!("{owner}.{}", field.name));
                }
            }
        }
        names
    }

    /// How many call sites and static closures name each function, over the
    /// whole module. Only the ones that say which function they reach: a call
    /// through a vtable, a method slot or a closure value is not counted.
    pub fn static_call_sites(&self) -> std::collections::HashMap<usize, u32> {
        // the bodies that are AIR were counted when their facts were made
        let mut sites = self
            .body_facts
            .get()
            .map_or_else(Default::default, |facts| facts.call_sites.clone());
        for f in &self.functions {
            for op in f.ops() {
                match op {
                    Opcode::Call0 { fun, .. }
                    | Opcode::Call1 { fun, .. }
                    | Opcode::Call2 { fun, .. }
                    | Opcode::Call3 { fun, .. }
                    | Opcode::Call4 { fun, .. }
                    | Opcode::CallN { fun, .. }
                    | Opcode::StaticClosure { fun, .. } => {
                        *sites.entry(fun.0).or_insert(0) += 1;
                    }
                    _ => {}
                }
            }
        }
        sites
    }

    /// How many fields this type inherits, so a binding's chain-wide field
    /// index can be turned back into one of the type's own fields.
    fn inherited_field_count(&self, obj: &HLTypeObj) -> usize {
        let mut count = 0usize;
        let mut parent = obj.super_.clone();
        // Bounded by the type table: a malformed chain must not spin here.
        for _ in 0..self.types.len() {
            let Some(tref) = parent.clone() else { break };
            let Some(sup) = self.types.get(tref.0).and_then(|t| t.obj.as_ref()) else {
                break;
            };
            count += sup.fields.len();
            parent = sup.super_.clone();
        }
        count
    }

    /// Facts about every function body: recorded by the decoder, and gathered
    /// from the bodies on first use for a program built any other way.
    pub fn body_facts(&self) -> &BodyFacts {
        self.body_facts.get_or_init(|| {
            let mut facts = BodyFacts::default();
            for f in &self.functions {
                facts.note(f);
            }
            facts.finish(&self.natives);
            facts
        })
    }

    /// Records what the bodies that are AIR say, with the facts of the others: their calls, the
    /// types they allocate, and the functions that read the call stack.
    pub fn note_air_bodies(&mut self, bodies: &[(usize, &air::v2::Function)]) {
        let gathered = self.body_facts.get().is_some();
        let mut facts = self.body_facts.take().unwrap_or_default();
        if !gathered {
            for f in &self.functions {
                facts.note(f);
            }
        }
        for (findex, body) in bodies {
            facts.note_air(*findex, body);
        }
        facts.finish(&self.natives);
        self.body_facts = std::sync::OnceLock::from(facts);
    }

    /// Whether function `findex` reads the call stack; see
    /// [`BodyFacts::stack_readers`].
    pub fn reads_call_stack(&self, findex: usize) -> bool {
        self.body_facts().stack_readers.contains(&findex)
    }

    /// Append a function, keeping [`DecodedBytecode::body_facts`] current.
    pub(crate) fn push_function(&mut self, f: HLFunction) {
        if let Some(facts) = self.body_facts.get_mut() {
            facts.note(&f);
            facts.finish(&self.natives);
        }
        self.functions.push(f);
    }

    /// Compute a hash for every bytecode function, keyed by findex.
    /// Used for hot-reload diffing: functions with identical hashes are unchanged.
    ///
    /// An opcode names a pool entry by index, so the hash folds in the
    /// CONTENT behind every index the function reaches: literal ints, floats,
    /// strings and bytes, and the constant object a global is pre-initialised
    /// with. A change that only edits a pool entry leaves the opcode stream
    /// byte-identical, and this is what still tells the two versions apart.
    /// The pool indices themselves are left out: a pool that grows ahead of
    /// an entry moves its index and not what it names.
    pub fn compute_function_hashes(&self) -> std::collections::HashMap<usize, u32> {
        use crate::opcodes::Opcode;
        use crate::types::HashSkips;
        let skip = HashSkips {
            pools: true,
            ..HashSkips::default()
        };

        let mut global_hashes: std::collections::HashMap<usize, u32> =
            std::collections::HashMap::new();
        for c in &self.constants {
            let mut visiting = Vec::new();
            let h = self.hash_constant_object(c.global as usize, &mut visiting);
            global_hashes.insert(c.global as usize, h);
        }

        self.functions
            .iter()
            .map(|f| {
                let mut h = f.compute_hash_skipping(skip);
                for op in f.ops() {
                    match op {
                        Opcode::Int { ptr, .. } => {
                            if let Some(v) = self.ints.get(ptr.0) {
                                h = H32(h, *v as u32);
                            }
                        }
                        Opcode::Float { ptr, .. } => {
                            if let Some(v) = self.floats.get(ptr.0) {
                                let bits = v.to_bits();
                                h = H32(h, bits as u32);
                                h = H32(h, (bits >> 32) as u32);
                            }
                        }
                        Opcode::String { ptr, .. } => {
                            if let Some(s) = self.strings.get(ptr.0) {
                                h = hash_bytes(h, s.as_bytes());
                            }
                        }
                        Opcode::DynGet { field, .. } | Opcode::DynSet { field, .. } => {
                            if let Some(s) = self.strings.get(field.0) {
                                h = hash_bytes(h, s.as_bytes());
                            }
                        }
                        Opcode::Bytes { ptr, .. } => {
                            h = hash_bytes(h, self.bytes_entry(ptr.0));
                        }
                        Opcode::GetGlobal { global, .. } | Opcode::SetGlobal { global, .. } => {
                            if let Some(gh) = global_hashes.get(&global.0) {
                                h = H32(h, *gh);
                            }
                        }
                        _ => {}
                    }
                }
                (f.findex as usize, h)
            })
            .collect()
    }

    /// The bytes-pool entry at `idx`: from its start offset to the next
    /// entry's, or to the end of the pool for the last one.
    pub(crate) fn bytes_entry(&self, idx: usize) -> &[u8] {
        let Some(&start) = self.bytes_pos.get(idx) else {
            return &[];
        };
        let end = self
            .bytes_pos
            .get(idx + 1)
            .copied()
            .unwrap_or(self.bytes_data.len());
        self.bytes_data.get(start..end).unwrap_or(&[])
    }

    /// Hash of the constant object pre-initialising `global`, by the VALUES
    /// its fields resolve to: ints, floats and strings through their pools,
    /// a field holding another constant global through that global's own
    /// hash, everything else by its raw operand. Fields are resolved the way
    /// `init_constants` fills them, per the declared field kind.
    fn hash_constant_object(&self, global: usize, visiting: &mut Vec<usize>) -> u32 {
        use crate::hl;
        let mut h = H32(0, global as u32);
        let Some(c) = self.constants.iter().find(|c| c.global as usize == global) else {
            return h;
        };
        if visiting.contains(&global) {
            return h;
        }
        visiting.push(global);
        let fields = self
            .globals
            .get(global)
            .and_then(|t| self.types.get(t.0))
            .and_then(|t| t.obj.as_ref())
            .map(|o| o.fields.as_slice())
            .unwrap_or(&[]);
        for (j, &v) in c.fields.iter().enumerate() {
            let kind = fields
                .get(j)
                .and_then(|f| self.types.get(f.type_.0))
                .map(|t| t.kind)
                .unwrap_or(hl::hl_type_kind_HVOID);
            match kind {
                hl::hl_type_kind_HI32
                | hl::hl_type_kind_HBOOL
                | hl::hl_type_kind_HUI8
                | hl::hl_type_kind_HUI16
                | hl::hl_type_kind_HI64 => {
                    h = H32(h, self.ints.get(v as usize).copied().unwrap_or(v) as u32);
                }
                hl::hl_type_kind_HF64 | hl::hl_type_kind_HF32 => {
                    let bits = self
                        .floats
                        .get(v as usize)
                        .copied()
                        .unwrap_or(0.0)
                        .to_bits();
                    h = H32(h, bits as u32);
                    h = H32(h, (bits >> 32) as u32);
                }
                hl::hl_type_kind_HBYTES => {
                    if let Some(s) = self.strings.get(v as usize) {
                        h = hash_bytes(h, s.as_bytes());
                    }
                }
                hl::hl_type_kind_HOBJ | hl::hl_type_kind_HSTRUCT => {
                    h = H32(h, self.hash_constant_object(v as usize, visiting));
                }
                _ => h = H32(h, v as u32),
            }
        }
        visiting.pop();
        h
    }
}

pub(crate) fn hash_bytes(mut h: u32, bytes: &[u8]) -> u32 {
    for b in bytes {
        h = H(h, *b);
    }
    H(h, 0)
}

pub fn str_to_uchar_ptr(s: &str) -> Vec<u16> {
    // Counted first: `collect` from `encode_utf16` only knows a lower bound, so
    // it grows by doubling, and a string constant keeps its vector for the life
    // of the program.
    let mut units = Vec::with_capacity(s.encode_utf16().count());
    units.extend(s.encode_utf16());
    units
}

/// `s` as UTF-16 units and a NUL, in a vector of exactly that length, for a
/// name that is leaked and so kept for the life of the program.
pub(crate) fn str_to_uchar_z(s: &str) -> Vec<u16> {
    let mut units = Vec::with_capacity(s.encode_utf16().count() + 1);
    units.extend(s.encode_utf16());
    units.push(0);
    units
}

pub(crate) const CRC_TABLE: [u32; 256] = [
    0x00000000, 0x04c11db7, 0x09823b6e, 0x0d4326d9, 0x130476dc, 0x17c56b6b, 0x1a864db2, 0x1e475005,
    0x2608edb8, 0x22c9f00f, 0x2f8ad6d6, 0x2b4bcb61, 0x350c9b64, 0x31cd86d3, 0x3c8ea00a, 0x384fbdbd,
    0x4c11db70, 0x48d0c6c7, 0x4593e01e, 0x4152fda9, 0x5f15adac, 0x5bd4b01b, 0x569796c2, 0x52568b75,
    0x6a1936c8, 0x6ed82b7f, 0x639b0da6, 0x675a1011, 0x791d4014, 0x7ddc5da3, 0x709f7b7a, 0x745e66cd,
    0x9823b6e0, 0x9ce2ab57, 0x91a18d8e, 0x95609039, 0x8b27c03c, 0x8fe6dd8b, 0x82a5fb52, 0x8664e6e5,
    0xbe2b5b58, 0xbaea46ef, 0xb7a96036, 0xb3687d81, 0xad2f2d84, 0xa9ee3033, 0xa4ad16ea, 0xa06c0b5d,
    0xd4326d90, 0xd0f37027, 0xddb056fe, 0xd9714b49, 0xc7361b4c, 0xc3f706fb, 0xceb42022, 0xca753d95,
    0xf23a8028, 0xf6fb9d9f, 0xfbb8bb46, 0xff79a6f1, 0xe13ef6f4, 0xe5ffeb43, 0xe8bccd9a, 0xec7dd02d,
    0x34867077, 0x30476dc0, 0x3d044b19, 0x39c556ae, 0x278206ab, 0x23431b1c, 0x2e003dc5, 0x2ac12072,
    0x128e9dcf, 0x164f8078, 0x1b0ca6a1, 0x1fcdbb16, 0x018aeb13, 0x054bf6a4, 0x0808d07d, 0x0cc9cdca,
    0x7897ab07, 0x7c56b6b0, 0x71159069, 0x75d48dde, 0x6b93dddb, 0x6f52c06c, 0x6211e6b5, 0x66d0fb02,
    0x5e9f46bf, 0x5a5e5b08, 0x571d7dd1, 0x53dc6066, 0x4d9b3063, 0x495a2dd4, 0x44190b0d, 0x40d816ba,
    0xaca5c697, 0xa864db20, 0xa527fdf9, 0xa1e6e04e, 0xbfa1b04b, 0xbb60adfc, 0xb6238b25, 0xb2e29692,
    0x8aad2b2f, 0x8e6c3698, 0x832f1041, 0x87ee0df6, 0x99a95df3, 0x9d684044, 0x902b669d, 0x94ea7b2a,
    0xe0b41de7, 0xe4750050, 0xe9362689, 0xedf73b3e, 0xf3b06b3b, 0xf771768c, 0xfa325055, 0xfef34de2,
    0xc6bcf05f, 0xc27dede8, 0xcf3ecb31, 0xcbffd686, 0xd5b88683, 0xd1799b34, 0xdc3abded, 0xd8fba05a,
    0x690ce0ee, 0x6dcdfd59, 0x608edb80, 0x644fc637, 0x7a089632, 0x7ec98b85, 0x738aad5c, 0x774bb0eb,
    0x4f040d56, 0x4bc510e1, 0x46863638, 0x42472b8f, 0x5c007b8a, 0x58c1663d, 0x558240e4, 0x51435d53,
    0x251d3b9e, 0x21dc2629, 0x2c9f00f0, 0x285e1d47, 0x36194d42, 0x32d850f5, 0x3f9b762c, 0x3b5a6b9b,
    0x0315d626, 0x07d4cb91, 0x0a97ed48, 0x0e56f0ff, 0x1011a0fa, 0x14d0bd4d, 0x19939b94, 0x1d528623,
    0xf12f560e, 0xf5ee4bb9, 0xf8ad6d60, 0xfc6c70d7, 0xe22b20d2, 0xe6ea3d65, 0xeba91bbc, 0xef68060b,
    0xd727bbb6, 0xd3e6a601, 0xdea580d8, 0xda649d6f, 0xc423cd6a, 0xc0e2d0dd, 0xcda1f604, 0xc960ebb3,
    0xbd3e8d7e, 0xb9ff90c9, 0xb4bcb610, 0xb07daba7, 0xae3afba2, 0xaafbe615, 0xa7b8c0cc, 0xa379dd7b,
    0x9b3660c6, 0x9ff77d71, 0x92b45ba8, 0x9675461f, 0x8832161a, 0x8cf30bad, 0x81b02d74, 0x857130c3,
    0x5d8a9099, 0x594b8d2e, 0x5408abf7, 0x50c9b640, 0x4e8ee645, 0x4a4ffbf2, 0x470cdd2b, 0x43cdc09c,
    0x7b827d21, 0x7f436096, 0x7200464f, 0x76c15bf8, 0x68860bfd, 0x6c47164a, 0x61043093, 0x65c52d24,
    0x119b4be9, 0x155a565e, 0x18197087, 0x1cd86d30, 0x029f3d35, 0x065e2082, 0x0b1d065b, 0x0fdc1bec,
    0x3793a651, 0x3352bbe6, 0x3e119d3f, 0x3ad08088, 0x2497d08d, 0x2056cd3a, 0x2d15ebe3, 0x29d4f654,
    0xc5a92679, 0xc1683bce, 0xcc2b1d17, 0xc8ea00a0, 0xd6ad50a5, 0xd26c4d12, 0xdf2f6bcb, 0xdbee767c,
    0xe3a1cbc1, 0xe760d676, 0xea23f0af, 0xeee2ed18, 0xf0a5bd1d, 0xf464a0aa, 0xf9278673, 0xfde69bc4,
    0x89b8fd09, 0x8d79e0be, 0x803ac667, 0x84fbdbd0, 0x9abc8bd5, 0x9e7d9662, 0x933eb0bb, 0x97ffad0c,
    0xafb010b1, 0xab710d06, 0xa6322bdf, 0xa2f33668, 0xbcb4666d, 0xb8757bda, 0xb5365d03, 0xb1f740b4,
];

pub fn H(hash: u32, b: u8) -> u32 {
    (hash >> 8) ^ CRC_TABLE[((hash ^ u32::from(b)) & 0xFF) as usize]
}

pub fn H32(hash: u32, i: u32) -> u32 {
    let mut result = hash;
    result = H(result, (i & 0xFF) as u8);
    result = H(result, ((i >> 8) & 0xFF) as u8);
    result = H(result, ((i >> 16) & 0xFF) as u8);
    result = H(result, ((i >> 24) & 0xFF) as u8);
    result
}

#[cfg(test)]
mod uchar_tests {
    use super::{str_to_uchar_ptr, str_to_uchar_z};

    /// A name kept for the life of the program has no capacity beyond its
    /// length, whatever the string is made of.
    #[test]
    fn a_kept_name_has_no_spare_capacity() {
        let mut words = vec![String::new()];
        for n in 1..70 {
            words.push("a".repeat(n));
            words.push("é".repeat(n));
            words.push("x😀".repeat(n));
        }
        for w in &words {
            let units = str_to_uchar_ptr(w);
            assert_eq!(units.len(), w.encode_utf16().count());
            assert_eq!(units.capacity(), units.len(), "{w:?}");
            let z = str_to_uchar_z(w);
            assert_eq!(z.last(), Some(&0));
            assert_eq!(z[..z.len() - 1], units[..]);
            assert_eq!(z.capacity(), z.len(), "{w:?}");
        }
    }
}

#[cfg(test)]
mod test {
    use super::BytecodeDecoder;
    use crate::native_lib::init_std_library;
    use std::fs::File;
    use std::io::{BufRead, BufReader, Read};
    use std::path::*;
    use std::str::FromStr;

    #[test]
    fn decode_binary() -> Result<(), std::io::Error> {
        init_std_library();

        let mut cwd =
            PathBuf::from_str(env!("CARGO_MANIFEST_DIR")).expect("Expected to get manifest path");
        cwd.push("test/test.hl");

        println!("{:?}", cwd.try_exists().err());

        let mut bytecode = BytecodeDecoder::decode(&cwd)?;

        // println!("Functions \n{:?}", bytecode.functions.len());

        // let mut reader = &mut BufReader::with_capacity(512 * 1024, File::open(cwd.as_path())?);
        // let finder = memchr::memmem::Finder::new("HLB");
        // loop {
        //     let buffer = reader.fill_buf()?;
        //     if let Some(index) = finder.find(buffer) {
        //         reader.consume(index);

        //         break;
        //     }
        //     let len = buffer.len();
        //     // Edge case is when this buffer ends with 'HL', we must not consume
        //     // the last 2 bytes, so they can be used for the next search.
        //     reader.consume(len - 2);
        // }

        Ok(())
    }

    #[test]
    fn bodies_stay_encoded_until_read_and_decode_whole() -> Result<(), std::io::Error> {
        init_std_library();
        let mut path =
            PathBuf::from_str(env!("CARGO_MANIFEST_DIR")).expect("Expected to get manifest path");
        path.push("test/test.hl");
        let bc = BytecodeDecoder::decode(&path)?;
        if std::env::var("ASH_DECODE_EAGER").is_ok_and(|v| v == "1") {
            return Ok(());
        }
        assert!(bc.has_debug, "the fixture carries debug positions");
        assert!(bc.functions.iter().all(|f| !f.body().is_decoded()));

        for f in &bc.functions {
            let n = f.ops().len();
            assert!(f.body().is_decoded());
            assert_eq!(f.debug().len(), 2 * n, "findex {}", f.findex);
        }

        // Replacing the ops of a body that is still encoded keeps its debug
        // positions. The expected values come from the first decode.
        let k = bc
            .functions
            .iter()
            .position(|f| f.ops().len() > 1)
            .expect("a function with ops");
        let again = BytecodeDecoder::decode(&path)?;
        let mut f = again.functions[k].clone();
        assert!(!f.body().is_decoded());
        f.set_ops(bc.functions[k].ops().to_vec());
        assert_eq!(f.debug(), bc.functions[k].debug());
        assert_eq!(format!("{:?}", f.ops()), format!("{:?}", bc.functions[k].ops()));
        Ok(())
    }

    #[test]
    fn a_body_read_by_chunk_matches_the_body_decoded_whole() -> Result<(), std::io::Error> {
        init_std_library();
        let mut path =
            PathBuf::from_str(env!("CARGO_MANIFEST_DIR")).expect("Expected to get manifest path");
        path.push("test/tests/test_stdlib.hl");
        let bytes = std::fs::read(&path)?;
        let ptr = std::mem::size_of::<usize>();
        // Every body is recorded for decoding by chunk.
        let chunked = BytecodeDecoder::decode_slice_chunked(&bytes, ptr, 1)?;
        let whole = BytecodeDecoder::decode_slice_chunked(&bytes, ptr, usize::MAX)?;
        let mut multi_chunk = 0;
        for (c, w) in chunked.functions.iter().zip(&whole.functions) {
            let n = w.ops().len();
            if n == 0 {
                continue;
            }
            assert!(c.body().is_chunked(), "findex {}", c.findex);
            multi_chunk += usize::from(n > super::CHUNK_OPS);
            // Read back to front, so a later chunk decodes before an earlier.
            for pc in (0..n).rev() {
                assert_eq!(
                    format!("{:?}", c.op_at(pc)),
                    format!("{:?}", w.ops().get(pc)),
                    "findex {} pc {pc}",
                    c.findex
                );
            }
            assert!(c.op_at(n).is_none());
            // Reading by chunk leaves the whole body encoded, and the debug
            // pairs decode on their own.
            assert!(!c.body().is_decoded());
            assert_eq!(c.debug(), w.debug(), "findex {}", c.findex);
            assert_eq!(c.body().decoded_chunks(), n.div_ceil(super::CHUNK_OPS));
        }
        assert!(multi_chunk > 0, "the fixture has a body longer than one chunk");
        Ok(())
    }

    #[test]
    fn stack_readers_follow_static_calls_to_the_stack_natives() {
        use super::DecodedBytecode;
        use crate::opcodes::{Opcode, RefFun, Reg};
        use crate::types::{HLFunction, HLNative};

        let calling = |findex: i32, callee: usize| {
            let mut f = HLFunction::with_body(
                vec![Opcode::Call0 {
                    dst: Reg(0),
                    fun: RefFun(callee),
                }],
                Vec::new(),
            );
            f.findex = findex;
            f
        };
        let mut bc = DecodedBytecode {
            natives: vec![HLNative {
                lib: "std".into(),
                name: "call_stack".into(),
                findex: 50,
                ..HLNative::default()
            }],
            // 1 reads the stack; 2 reaches it through 1; 3 calls neither.
            functions: vec![calling(1, 50), calling(2, 1), calling(3, 4)],
            ..DecodedBytecode::default()
        };
        assert!(bc.reads_call_stack(1) && bc.reads_call_stack(2));
        assert!(!bc.reads_call_stack(3));

        // A function appended later that calls a reader is one too.
        bc.push_function(calling(5, 2));
        assert!(bc.reads_call_stack(5));
    }

    #[test]
    fn body_facts_record_calls_closures_and_allocations_and_follow_pushes() {
        use super::DecodedBytecode;
        use crate::opcodes::{Opcode, RefFun, Reg};
        use crate::types::{HLFunction, TypeRef};

        let mut caller = HLFunction::with_body(
            vec![
                Opcode::Call1 {
                    dst: Reg(0),
                    fun: RefFun(7),
                    arg0: Reg(1),
                },
                Opcode::StaticClosure {
                    dst: Reg(0),
                    fun: RefFun(9),
                },
                Opcode::New { dst: Reg(1) },
            ],
            Vec::new(),
        );
        caller.regs = vec![TypeRef(0), TypeRef(42)];
        let mut bc = DecodedBytecode {
            functions: vec![caller],
            ..DecodedBytecode::default()
        };
        let facts = bc.body_facts();
        assert!(facts.called.contains(&7) && facts.called.contains(&9));
        assert!(facts.instantiated.contains(&42));
        assert!(!facts.called.contains(&11));

        // A function appended once the facts exist is folded in.
        bc.push_function(HLFunction::with_body(
            vec![Opcode::Call0 {
                dst: Reg(0),
                fun: RefFun(11),
            }],
            Vec::new(),
        ));
        assert!(bc.body_facts().called.contains(&11));
    }

    /// The hash of a function that loads string `at` of `strings` and
    /// returns it.
    fn hash_of_string_load(strings: &[&str], at: usize) -> u32 {
        use super::DecodedBytecode;
        use crate::opcodes::{Opcode, RefString, Reg};
        use crate::types::HLFunction;

        let bc = DecodedBytecode {
            strings: strings.iter().map(|s| s.to_string()).collect(),
            functions: vec![HLFunction::with_body(
                vec![
                    Opcode::String {
                        dst: Reg(0),
                        ptr: RefString(at),
                    },
                    Opcode::Ret { ret: Reg(0) },
                ],
                Vec::new(),
            )],
            ..DecodedBytecode::default()
        };
        bc.compute_function_hashes()[&0]
    }

    /// The hash of a function that reads field `at` of `strings` by name.
    fn hash_of_field_read(strings: &[&str], at: usize) -> u32 {
        use super::DecodedBytecode;
        use crate::opcodes::{Opcode, RefString, Reg};
        use crate::types::HLFunction;

        let bc = DecodedBytecode {
            strings: strings.iter().map(|s| s.to_string()).collect(),
            functions: vec![HLFunction::with_body(
                vec![
                    Opcode::DynGet {
                        dst: Reg(0),
                        obj: Reg(1),
                        field: RefString(at),
                    },
                    Opcode::Ret { ret: Reg(0) },
                ],
                Vec::new(),
            )],
            ..DecodedBytecode::default()
        };
        bc.compute_function_hashes()[&0]
    }

    /// A field named by a string is hashed by the string, whichever index it
    /// has: a rename is a change even where the index stays.
    #[test]
    fn a_field_read_by_name_is_hashed_by_the_name() {
        assert_eq!(
            hash_of_field_read(&["a", "b"], 1),
            hash_of_field_read(&["a", "new", "b"], 2)
        );
        assert_ne!(
            hash_of_field_read(&["a", "b"], 1),
            hash_of_field_read(&["a", "c"], 1)
        );
    }

    /// A string added ahead of the one a function loads moves its index and
    /// not the string, so the function is the same function.
    #[test]
    fn a_pool_that_grows_ahead_of_an_entry_leaves_the_function_unchanged() {
        assert_eq!(
            hash_of_string_load(&["a", "b"], 1),
            hash_of_string_load(&["a", "new", "b"], 2)
        );
        assert_ne!(
            hash_of_string_load(&["a", "b"], 1),
            hash_of_string_load(&["a", "c"], 1)
        );
    }
}

/// Where each parameter of an enum constructor lives, and the constructor's
/// size, for a target whose pointer is `pointer_size` bytes.
///
/// Mirrors the runtime's `hlp_init_enum`: the header is `hl_type* t` +
/// `int index` with no padding after it, and each parameter is padded to
/// its natural alignment -- eight for a 64-bit scalar even where a pointer
/// is four, because the runtime pads with `align_of::<i64>()` and that is
/// eight on wasm32. This table once capped alignment at the pointer size,
/// which agreed with the runtime on every 64-bit host and on nothing else.
///
/// This is the one place the layout is written down. The decoder uses it
/// for the offsets compiled code reads, and the data emitter uses it for
/// the offsets baked into a cross-compiled type table; the emitter used to
/// copy the HOST runtime's, so a wasm build's `Std.string(C(0, "h"))`
/// printed `C(161864,null)` -- the string where the runtime expected the
/// int -- while compiled code, reading its own offsets, saw the right
/// values and passed every direct test of the same enum.
pub(crate) fn enum_construct_layout(
    param_kinds: impl Iterator<Item = hl::hl_type_kind>,
    pointer_size: usize,
) -> (Vec<i32>, i32) {
    let mut offset = pointer_size + std::mem::size_of::<i32>();
    let mut offsets = Vec::new();
    for kind in param_kinds {
        let (size, align) = BytecodeDecoder::type_size_align(kind, pointer_size);
        offset = (offset + align - 1) & !(align - 1);
        offsets.push(offset as i32);
        offset += size;
    }
    (offsets, offset as i32)
}

#[cfg(test)]
mod magic_tests {
    use super::BytecodeDecoder;

    /// A file that is not bytecode is refused, however its last bytes fall.
    #[test]
    fn a_file_without_the_magic_header_is_an_error_not_a_hang() {
        for len in [0, 1, 2, 3, 100, 70_000] {
            let mut file = vec![0xCF, 0xFA, 0xED, 0xFE];
            file.resize(len, 7);
            let error = BytecodeDecoder::decode_slice(&file, 8).err();
            assert!(error.is_some(), "{len} bytes decoded");
        }
    }
}
