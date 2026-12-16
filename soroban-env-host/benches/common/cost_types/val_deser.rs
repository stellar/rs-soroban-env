use soroban_env_host::{
    cost_runner::ValDeserRun,
    xdr::{ScBytes, ScMap, ScMapEntry, ScVal, WriteXdr},
    DEFAULT_XDR_RW_LIMITS,
};

use super::{ValSerMeasure, MAX_DEPTH};
use crate::common::HostCostMeasurement;

/// Environment variable selecting the worst-case sample shape.
const SHAPE_VAR: &str = "VAL_DESER_SHAPE";
const SHAPES: &[&str] = &["void", "map1", "bytes4", "chain", "nested_u64"];
/// The shape with the highest measured cost per read.
const DEFAULT_SHAPE: &str = "chain";

pub(crate) struct ValDeserMeasure;

fn flat_vec(elem: ScVal, n: u64) -> ScVal {
    ScVal::Vec(Some(vec![elem; n as usize].try_into().unwrap()))
}

fn single_entry_map() -> ScVal {
    let entry = ScMapEntry {
        key: ScVal::Void,
        val: ScVal::Void,
    };
    ScVal::Map(Some(ScMap(vec![entry].try_into().unwrap())))
}

// A flat vector of chains, each `MAX_DEPTH` nested one-element vectors ending
// in a `Void`. Every level is one small allocation for three reads.
fn chains(n: u64) -> ScVal {
    let mut chain = ScVal::Void;
    for _ in 0..MAX_DEPTH {
        chain = flat_vec(chain, 1);
    }
    flat_vec(chain, (n / MAX_DEPTH).max(1))
}

// A deeply nested structure looking like this:
//
//                             Vec
//                       /      |       \
//                     Vec    U64(0)    U64(0)
//
//                /     |     \
//             Vec    U64(0)    U64(0)
//  ...
fn nested_u64(n: u64) -> ScVal {
    let elem_per_level = (n + MAX_DEPTH) / MAX_DEPTH;
    let mut v = ScVal::U64(0);
    let mut rem = n;
    for _i in 0..MAX_DEPTH {
        if rem == 0 || rem < elem_per_level {
            break;
        }
        let mut inner = vec![v; 1];
        inner.append(&mut vec![ScVal::U64(0); elem_per_level as usize]);
        v = ScVal::Vec(Some(inner.try_into().unwrap()));
        rem -= elem_per_level;
    }
    v
}

impl HostCostMeasurement for ValDeserMeasure {
    type Runner = ValDeserRun;
    const STEP_SIZE: u64 = 128;

    fn new_random_case(
        host: &soroban_env_host::Host,
        rng: &mut rand::prelude::StdRng,
        input: u64,
    ) -> Vec<u8> {
        let scval = ValSerMeasure::new_random_case(host, rng, input);
        scval.0.to_xdr(DEFAULT_XDR_RW_LIMITS).unwrap()
    }

    // `ValDeser` is charged on the number of reads. Its cpu param is an upper
    // bound estimated from this measurement; its memory param is analytical.
    // The worst case is the shape with the highest cost per read, and which
    // one that is depends on how the decoder and the allocator behave. The
    // candidates are kept here and selected with `VAL_DESER_SHAPE`; the
    // default is the dearest one measured.
    fn new_worst_case(
        _host: &soroban_env_host::Host,
        _rng: &mut rand::prelude::StdRng,
        input: u64,
    ) -> Vec<u8> {
        let n = Self::INPUT_BASE_SIZE + input * Self::STEP_SIZE;
        let shape = std::env::var(SHAPE_VAR).unwrap_or_else(|_| DEFAULT_SHAPE.to_string());
        let v = match shape.as_str() {
            "void" => flat_vec(ScVal::Void, n),
            "map1" => flat_vec(single_entry_map(), n),
            "bytes4" => flat_vec(ScVal::Bytes(ScBytes(vec![0u8; 4].try_into().unwrap())), n),
            "chain" => chains(n),
            "nested_u64" => nested_u64(n),
            other => panic!("unknown {SHAPE_VAR} {other:?}, expected one of {SHAPES:?}"),
        };
        v.to_xdr(DEFAULT_XDR_RW_LIMITS).unwrap()
    }
}
