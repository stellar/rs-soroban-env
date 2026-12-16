use std::{cell::RefCell, cmp::Ordering};

use crate::{
    budget::{AsBudget, Budget},
    host::{
        declared_size::DeclaredSizeForMetering,
        metered_clone::{MeteredClone, MeteredIterator},
        metered_xdr::{metered_from_xdr_with_budget, metered_write_xdr, MAX_READS_PER_DECODE},
    },
    host_object::HostVec,
    xdr::{
        AccountId, ContractCostType, ContractExecutable, ContractExecutableExternalRef, ContractId,
        ContractIdPreimage, ContractIdPreimageFromAddress, CreateContractArgs,
        CreateContractArgsV2, Hash, HostFunction, InvokeContractArgs, PublicKey, ScAddress,
        ScBytes, ScMap, ScMapEntry, ScString, ScVal, Uint256, WriteXdr,
    },
    AddressObject, Compare, Env, ErrorHandler, Host, HostError, Symbol, U32Val, Val,
    DEFAULT_XDR_RW_LIMITS,
};
use expect_test::{self, expect};
use soroban_env_common::xdr::{ScErrorCode, ScErrorType};
use soroban_test_wasms::{ADD_I32, ALLOC, INVOKE_CONTRACT, VEC};

#[test]
fn xdr_object_conversion() -> Result<(), HostError> {
    let host = observe_host!(Host::test_host_with_prng());
    let _ = host.clone().test_budget(100_000, 100_000).enable_model(
        ContractCostType::MemCpy,
        1,
        0,
        1,
        0,
    );
    let scmap: ScMap = host.map_err(
        vec![
            ScMapEntry {
                key: ScVal::U32(1),
                val: ScVal::U32(2),
            },
            ScMapEntry {
                key: ScVal::U32(2),
                val: ScVal::U32(4),
            },
        ]
        .try_into(),
    )?;
    host.to_host_val(&ScVal::Map(Some(scmap)))?;
    host.with_budget(|budget| {
        // 3 iterations:
        // - 1 for the vec cpy
        // - 1 for the bulk bytes cpy
        // - 1 for Vec -> MeteredOrdMap element scan
        assert_eq!(budget.get_tracker(ContractCostType::MemCpy)?.iterations, 3);
        // 120 bytes in total:
        // - 72 bytes copied for the ScVal->Val conversion: 24 (Vec bytes) + 2 (map entries) x (8 (padding bytes) + 8 (key bytes) + 8 (val bytes))
        // - 48 bytes for element scan: 2 elements * 24 bytes per element (8 padding bytes + 8 key bytes + 8 val bytes)
        assert_eq!(
            budget.get_tracker(ContractCostType::MemCpy)?.inputs,
            Some(120)
        );
        Ok(())
    })?;
    Ok(())
}

#[test]
fn vm_hostfn_invocation() -> Result<(), HostError> {
    let host = Host::test_host_with_recording_footprint();
    let id_obj = host.register_test_contract_wasm(VEC);
    // this contract requests initial pages = 16 worth of linear memory, not sure why
    let _ = host
        .clone()
        .test_budget(100_000, 1_048_576)
        .enable_model(ContractCostType::InvokeVmFunction, 10, 0, 1, 0)
        .enable_model(ContractCostType::DispatchHostFunction, 10, 0, 1, 0);

    // `vec_err` is a test contract function which calls `vec_new` (1 call)
    // and `vec_put` (1 call) so total input of 2 to the budget from `CostType::DispatchHostFunction`.
    let sym = Symbol::try_from_small_str("vec_err").unwrap();
    let args = host.test_vec_obj::<u32>(&[1])?;

    // try_call
    host.try_call(id_obj, sym, args)?;
    host.with_budget(|budget| {
        assert_eq!(
            budget
                .get_tracker(ContractCostType::InvokeVmFunction)?
                .iterations,
            1
        );
        assert_eq!(
            budget
                .get_tracker(ContractCostType::DispatchHostFunction)?
                .iterations,
            2
        );
        assert_eq!(budget.get_cpu_insns_consumed()?, 30);
        assert_eq!(budget.get_mem_bytes_consumed()?, 3);
        Ok(())
    })?;

    Ok(())
}

#[test]
fn test_vm_fuel_metering() -> Result<(), HostError> {
    use crate::testutils::wasm::wasm_module_with_4n_insns;
    let host = Host::test_host_with_recording_footprint();
    let id_obj = host.register_test_contract_wasm(&wasm_module_with_4n_insns(1000));
    let sym = Symbol::try_from_small_str("test").unwrap();
    let args = host.test_vec_obj::<u32>(&[4375])?;
    let budget_err = (ScErrorType::Budget, ScErrorCode::ExceededLimit);

    // successful call with sufficient budget
    let host = host
        .test_budget(100_000, 1_048_576)
        .enable_model(ContractCostType::WasmInsnExec, 6, 0, 0, 0)
        .enable_model(ContractCostType::MemAlloc, 0, 0, 0, 1);
    host.call(id_obj, sym, args)?;
    let (cpu_count, cpu_consumed, mem_consumed, wasm_mem_alloc) = host.with_budget(|budget| {
        Ok((
            budget
                .get_tracker(ContractCostType::WasmInsnExec)?
                .iterations,
            budget.get_cpu_insns_consumed()?,
            budget.get_mem_bytes_consumed()?,
            budget.get_wasm_mem_alloc()?,
        ))
    })?;
    assert_eq!(
        (cpu_count, cpu_consumed, wasm_mem_alloc, mem_consumed),
        (4005, 24030, 65536, 73686)
    );

    // giving it the exact required amount will succeed
    let (cpu_required, mem_required) = (cpu_consumed, mem_consumed);
    let host = host
        .test_budget(cpu_required, mem_required)
        .enable_model(ContractCostType::WasmInsnExec, 6, 0, 0, 0)
        .enable_model(ContractCostType::MemAlloc, 0, 0, 0, 1);
    host.clear_module_cache()?;
    host.call(id_obj, sym, args)?;
    host.with_budget(|budget| {
        assert_eq!(budget.get_cpu_insns_consumed()?, cpu_required);
        assert_eq!(budget.get_wasm_mem_alloc()?, wasm_mem_alloc);
        Ok(())
    })?;

    // give it one less cpu results in failure with no cpu consumption but full mem consumption
    let (cpu_required, mem_required) = (cpu_consumed - 1, mem_consumed);
    let host = host
        .test_budget(cpu_required, mem_required)
        .enable_model(ContractCostType::WasmInsnExec, 6, 0, 0, 0)
        .enable_model(ContractCostType::MemAlloc, 0, 0, 0, 1);
    host.clear_module_cache()?;
    let res = host.try_call(id_obj, sym, args);
    assert!(HostError::result_matches_err(res, budget_err));
    host.with_budget(|budget| {
        assert_eq!(budget.get_cpu_insns_consumed()?, 0);
        assert_eq!(budget.get_wasm_mem_alloc()?, wasm_mem_alloc);
        Ok(())
    })?;

    // give it less than 1 page of memory in failure with no cpu consumption or mem consumption
    let (cpu_required, mem_required) = (cpu_consumed, 65535);
    let host = host
        .test_budget(cpu_required, mem_required)
        .enable_model(ContractCostType::WasmInsnExec, 6, 0, 0, 0)
        .enable_model(ContractCostType::MemAlloc, 0, 0, 0, 1);
    host.clear_module_cache()?;
    let res = host.try_call(id_obj, sym, args);
    assert!(HostError::result_matches_err(res, budget_err));
    host.with_budget(|budget| {
        assert_eq!(budget.get_cpu_insns_consumed()?, 0);
        assert_eq!(budget.get_wasm_mem_alloc()?, 0);
        Ok(())
    })?;

    Ok(())
}

#[test]
fn metered_xdr() -> Result<(), HostError> {
    let host = Host::test_host_with_prng()
        .test_budget(100_000, 100_000)
        .enable_model(ContractCostType::ValSer, 0, 10, 0, 1)
        .enable_model(ContractCostType::ValDeser, 0, 10, 0, 1);
    let scmap: ScMap = host.map_err(
        vec![
            ScMapEntry {
                key: ScVal::U32(1),
                val: ScVal::U32(2),
            },
            ScMapEntry {
                key: ScVal::U32(2),
                val: ScVal::U32(4),
            },
        ]
        .try_into(),
    )?;
    let mut w = Vec::<u8>::new();
    metered_write_xdr(host.budget_ref(), &scmap, &mut w)?;
    host.with_budget(|budget| {
        assert_eq!(
            budget.get_tracker(ContractCostType::ValSer)?.inputs,
            Some(w.len() as u64)
        );
        Ok(())
    })?;

    host.metered_from_xdr::<ScMap>(w.as_slice())?;
    host.with_budget(|budget| {
        assert_eq!(
            budget.get_tracker(ContractCostType::ValDeser)?.inputs,
            // The number of reads: the length, four per entry (two tags
            // and two values), and the end-of-input probe.
            Some(10)
        );
        Ok(())
    })?;
    Ok(())
}

#[test]
fn metered_xdr_out_of_budget() -> Result<(), HostError> {
    let host = Host::test_host_with_prng()
        .test_budget(10, 10)
        .enable_model(ContractCostType::ValSer, 0, 10, 0, 1);
    let scmap: ScMap = host.map_err(
        vec![
            ScMapEntry {
                key: ScVal::U32(1),
                val: ScVal::U32(2),
            },
            ScMapEntry {
                key: ScVal::U32(2),
                val: ScVal::U32(4),
            },
        ]
        .try_into(),
    )?;
    let mut w = Vec::<u8>::new();
    let res = metered_write_xdr(host.budget_ref(), &scmap, &mut w);
    let code = (ScErrorType::Budget, ScErrorCode::ExceededLimit);
    assert!(HostError::result_matches_err(res, code));
    Ok(())
}

// Decoding this makes `n + 4` reads: tag, option flag, length, one per element,
// and the end-of-input probe.
fn vec_of_voids(n: usize) -> ScVal {
    ScVal::Vec(Some(vec![ScVal::Void; n].try_into().unwrap()))
}

// Decodes `value` and checks the three charges: the input bytes as `MemAlloc`
// and `MemCpy`, then `reads` as `ValDeser`.
fn assert_decode_charges(value: &ScVal, reads: u64) -> Result<(), HostError> {
    let (cpu_per_read, mem_per_read) = (10, 1);
    let host = Host::test_host_with_prng()
        .test_budget(u64::MAX, u64::MAX)
        .enable_model(ContractCostType::ValDeser, 0, cpu_per_read, 0, mem_per_read);
    let buf = value.to_xdr(DEFAULT_XDR_RW_LIMITS).unwrap();
    let decoded: ScVal = host.metered_from_xdr(&buf)?;
    assert_eq!(&decoded, value);

    host.with_budget(|budget| {
        let alloc = budget.get_tracker(ContractCostType::MemAlloc)?;
        assert_eq!(alloc.iterations, 1);
        assert_eq!(alloc.inputs, Some(buf.len() as u64));
        let cpy = budget.get_tracker(ContractCostType::MemCpy)?;
        assert_eq!(cpy.iterations, 1);
        assert_eq!(cpy.inputs, Some(buf.len() as u64));

        let deser = budget.get_tracker(ContractCostType::ValDeser)?;
        assert_eq!(deser.iterations, 1);
        assert_eq!(deser.inputs, Some(reads));
        assert_eq!(deser.cpu, cpu_per_read * reads);
        assert_eq!(deser.mem, mem_per_read * reads);
        Ok(())
    })
}

#[test]
fn metered_xdr_decode_charges_bytes_up_front_and_reads_after() -> Result<(), HostError> {
    // Reads scale with the number of items: 7 for a vector of three `Void`s.
    assert_decode_charges(&vec_of_voids(3), 7)?;

    // A 64 KiB byte string is 4 reads, the buffers portion is covered by
    // MemAlloc and MemCpy.
    let bytes = ScVal::Bytes(ScBytes(vec![7u8; 65_536].try_into().unwrap()));
    assert_decode_charges(&bytes, 4)
}

#[test]
fn metered_xdr_decode_past_the_read_limit() -> Result<(), HostError> {
    let host = Host::test_host_with_prng()
        .test_budget(u64::MAX, u64::MAX)
        .enable_model(ContractCostType::ValDeser, 0, 10, 0, 1);

    // Exactly at the limit.
    let value = vec_of_voids(MAX_READS_PER_DECODE as usize - 4);
    let buf = value.to_xdr(DEFAULT_XDR_RW_LIMITS).unwrap();
    let decoded: ScVal = metered_from_xdr_with_budget(&buf, host.budget_ref())?;
    assert_eq!(decoded, value);
    assert_eq!(
        host.budget_ref()
            .get_tracker(ContractCostType::ValDeser)?
            .inputs,
        Some(MAX_READS_PER_DECODE)
    );

    // One read more. The budget could pay for it, but the limit refuses it.
    let buf = vec_of_voids(MAX_READS_PER_DECODE as usize - 3)
        .to_xdr(DEFAULT_XDR_RW_LIMITS)
        .unwrap();
    let res = metered_from_xdr_with_budget::<ScVal>(&buf, host.budget_ref());
    let code = (ScErrorType::Budget, ScErrorCode::ExceededLimit);
    assert!(HostError::result_matches_err(res, code));
    Ok(())
}

#[test]
fn metered_xdr_decode_out_of_budget() -> Result<(), HostError> {
    // Memory for 1,000 reads; the decode makes 1,004, well within the read
    // limit.
    let host = Host::test_host_with_prng()
        .test_budget(u64::MAX, 1_000)
        .enable_model(ContractCostType::ValDeser, 0, 10, 0, 1);
    let buf = vec_of_voids(1_000).to_xdr(DEFAULT_XDR_RW_LIMITS).unwrap();
    let res = host.metered_from_xdr::<ScVal>(&buf);
    let code = (ScErrorType::Budget, ScErrorCode::ExceededLimit);
    assert!(HostError::result_matches_err(res, code));
    // The decode ran to the end; it is the charge for its reads that failed.
    assert_eq!(
        host.budget_ref()
            .get_tracker(ContractCostType::ValDeser)?
            .inputs,
        Some(1_004)
    );
    Ok(())
}

#[test]
fn map_insert_key_vec_obj() -> Result<(), HostError> {
    let mut host = Host::test_host_with_prng().test_budget(1000, 1000);
    let mut m = host.map_new()?;
    let k0 = host.test_vec_obj(&[2, 3])?;
    let v0: Val = 6_u32.into();
    let k1 = host.test_vec_obj(&[5, 6, 7])?;
    let v1: Val = 8_u32.into();
    m = host.map_put(m, k0.into(), v0)?;

    // now we enable various cost models
    host = host.enable_model(ContractCostType::VisitObject, 10, 0, 1, 0);
    host.map_put(m, k1.into(), v1)?;

    host.with_budget(|budget| {
        // 17 visit-objs =
        //    1 to ensure value integrity of key for first map-put
        //  + 1 to get map to do first map-put
        //  + 1 to ensure value integrity of key for second map-put
        //  + 1 to get map to do second map-put
        //  + 2 to check integrity of k0 and k1 for obj_cmp during lookup
        //  + 2 for actually doing comparison in obj_cmp
        //  + 4 more to do same 2+2 visits when validating order of new map
        //  + 5 lookups on objects returned from 5 host fn calls to check their integrity
        // = 17
        assert_eq!(
            budget
                .get_tracker(ContractCostType::VisitObject)?
                .iterations,
            17
        );
        // upper bound of number of map-accesses, counting both binary-search, point-access and validate-scan.
        Ok(())
    })?;

    Ok(())
}

#[test]
fn test_recursive_type_clone() -> Result<(), HostError> {
    let host = Host::test_host_with_prng()
        .test_budget(100000, 100000)
        .enable_model(ContractCostType::MemAlloc, 10, 0, 1, 0)
        .enable_model(ContractCostType::MemCpy, 10, 0, 1, 0);
    let scmap: ScMap = host.map_err(
        vec![
            ScMapEntry {
                key: ScVal::U32(1),
                val: ScVal::U32(2),
            },
            ScMapEntry {
                key: ScVal::U32(2),
                val: ScVal::U32(4),
            },
        ]
        .try_into(),
    )?;
    let v: Vec<Box<ScMap>> = vec![
        Box::new(scmap.clone()),
        Box::new(scmap.clone()),
        Box::new(scmap),
    ];

    v.metered_clone(host.as_budget())?;

    //*********************************************************************************************************************************************/
    /* Type(size, count) | Vec(24,1) ---> Box(8,3) ----> ScMap(24,3) --> Vec(24,3) ----> ScMapEntry(128,6) --> ScVal(64, 12) --> U32(4, 12)        */
    /* MemAlloc          |            8x3      +    24x3              +             128x6                                                    = 864 */
    /* MemCpy            |  24    +   8x3      +    24x3              +             128x6                                                    = 888 */
    //*********************************************************************************************************************************************/
    expect!["1248"].assert_eq(
        host.as_budget()
            .get_tracker(ContractCostType::MemAlloc)?
            .inputs
            .unwrap()
            .to_string()
            .as_str(),
    );
    // 600 = 576 + 24 is correct because we need to copy all the memory allocated, as well as the
    // memory layout of the top level type (Vec).
    expect!["1272"].assert_eq(
        host.as_budget()
            .get_tracker(ContractCostType::MemCpy)?
            .inputs
            .unwrap()
            .to_string()
            .as_str(),
    );
    Ok(())
}

#[test]
fn test_metered_collection() -> Result<(), HostError> {
    let budget = Budget::default();
    let v: Vec<i32> = vec![1, 2, -3, 4, -6, -11];
    let res = v
        .iter()
        .filter(|i| i.abs() > 3)
        .map(|i| Ok(i.unsigned_abs() as u64))
        .metered_collect::<Result<Vec<u64>, HostError>>(&budget)??;
    assert_eq!(res, vec![4, 6, 11]);
    Ok(())
}

#[test]
fn metered_collect_does_not_overallocate_memory() -> Result<(), HostError> {
    let budget = Budget::default();
    let n: usize = 1025;
    let src: Vec<u64> = (0..n as u64).collect();

    let fallible = src
        .iter()
        .map(|i| Ok(*i))
        .metered_collect::<Result<Vec<u64>, HostError>>(&budget)??;
    assert_eq!(fallible, src);
    assert_eq!(fallible.capacity(), n);
    Ok(())
}

#[test]
fn host_vec_push_and_scval_conversion_do_not_overallocate_memory() -> Result<(), HostError> {
    let host = Host::default();
    // One past a power of two, where growth by doubling would show.
    let n: usize = 1025;
    let mut vec = host.vec_new()?;
    for i in 0..n as u32 {
        vec = host.vec_push_back(vec, U32Val::from(i).to_val())?;
        host.visit_obj(vec, |hv: &HostVec| {
            assert_eq!(hv.len(), i as usize + 1);
            assert_eq!(hv.vec.capacity(), hv.len());
            Ok(())
        })?;
    }

    let ScVal::Vec(Some(scvec)) = host.from_host_val(vec.to_val())? else {
        panic!("expected a vector");
    };
    let elements: Vec<ScVal> = scvec.0.into();
    assert_eq!(elements.len(), n);
    assert_eq!(elements.capacity(), n);
    Ok(())
}

// This test is a sanity check to make sure we didn't accidentally change the cost schedule.
// If the cost schedule have changed, need to update this test by running
// `UPDATE_EXPECT=true cargo test`
#[test]
#[allow(unused_variables)]
fn total_amount_charged_from_random_inputs() -> Result<(), HostError> {
    let host = Host::default();
    let proto = Host::current_test_protocol();

    let mut tracker: Vec<(u64, Option<u64>)> = vec![
        (246, None),
        (1, Some(152)),
        (1, Some(65)),
        (1, Some(74)),
        (176, None),
        (97, None),
        (1, Some(49)),
        (1, Some(103)),
        (1, Some(193)),
        (226, None),
        (1, Some(227)),
        (1, Some(147)),
        (1, Some(147)),
        (47, None),
        (1, Some(1)),
        (1, None),
        (1, None),
        (1, None),
        (1, None),
        (1, None),
        (1, None),
        (1, None),
        (1, Some(1)),
    ];

    tracker.extend_from_slice(&[
        (1, Some(1)), /* ParseWasmInstructions*/
        (1, Some(1)), /* ParseWasmFunctions*/
        (1, Some(1)), /* ParseWasmGlobals*/
        (1, Some(1)), /* ParseWasmTableEntries*/
        (1, Some(1)), /* ParseWasmTypes*/
        (1, Some(1)), /* ParseWasmDataSegments*/
        (1, Some(1)), /* ParseWasmElemSegments*/
        (1, Some(1)), /* ParseWasmImports*/
        (1, Some(1)), /* ParseWasmExports*/
        (1, Some(1)), /* ParseWasmDataSegmentBytes*/
        (1, None),    /* InstantiateWasmInstructions*/
        (1, Some(1)), /* InstantiateWasmFunctions*/
        (1, Some(1)), /* InstantiateWasmGlobals*/
        (1, Some(1)), /* InstantiateWasmTableEntries*/
        (1, None),    /* InstantiateWasmTypes*/
        (1, Some(1)), /* InstantiateWasmDataSegments*/
        (1, Some(1)), /* InstantiateWasmElemSegments*/
        (1, Some(1)), /* InstantiateWasmImports*/
        (1, Some(1)), /* InstantiateWasmExports*/
        (1, Some(1)), /* InstantiateWasmDataSegmentBytes*/
        (1, None),    /* Sec1DecodePointUncompressed*/
        (1, None),    /* VerifyEcdsaSecp256r1Sig        */
    ]);

    tracker.extend_from_slice(&[
        (1, None),    /* Bls12381EncodeFp */
        (1, None),    /* Bls12381DecodeFp */
        (1, None),    /* Bls12381G1CheckPointOnCurve */
        (1, None),    /* Bls12381G1CheckPointInSubgroup */
        (1, None),    /* Bls12381G2CheckPointOnCurve */
        (1, None),    /* Bls12381G2CheckPointInSubgroup */
        (1, None),    /* Bls12381G1ProjectiveToAffine */
        (1, None),    /* Bls12381G2ProjectiveToAffine */
        (1, None),    /* Bls12381G1Add */
        (1, None),    /* Bls12381G1Mul */
        (1, Some(1)), /* Bls12381G1Msm */
        (1, None),    /* Bls12381MapFpToG1 */
        (1, Some(1)), /* Bls12381HashToG1 */
        (1, None),    /* Bls12381G2Add */
        (1, None),    /* Bls12381G2Mul */
        (1, Some(1)), /* Bls12381G2Msm */
        (1, None),    /* Bls12381MapFp2ToG2 */
        (1, Some(1)), /* Bls12381HashToG2 */
        (1, Some(1)), /* Bls12381Pairing */
        (1, None),    /* Bls12381FrFromU256 */
        (1, None),    /* Bls12381FrToU256 */
        (1, None),    /* Bls12381FrAddSub */
        (1, None),    /* Bls12381FrMul */
        (1, Some(1)), /* Bls12381FrPow */
        (1, None),    /* Bls12381FrInv */
    ]);

    for (ty, &(iterations, input)) in tracker.iter().enumerate() {
        host.with_budget(|b| b.bulk_charge(ContractCostType::VARIANTS[ty], iterations, input))?;
    }

    for (ty, &(iterations, input)) in tracker.iter().enumerate() {
        host.as_budget().with_shadow_mode(|| {
            host.as_budget()
                .bulk_charge(ContractCostType::VARIANTS[ty], iterations, input)
        })
    }

    let actual = format!("{:?}", host.as_budget());

    let expected = expect![[r#"
        ===============================================================================================================================================================================
        Cpu limit: 100000000; used: 72397051
        Mem limit: 41943040; used: 747146
        ===============================================================================================================================================================================
        CostType                           iterations     input          cpu_insns      mem_bytes      const_term_cpu      lin_term_cpu        const_term_mem      lin_term_mem        
        WasmInsnExec                       246            None           984            0              4                   0                   0                   0                   
        MemAlloc                           1              Some(152)      453            168            434                 16                  16                  128                 
        MemCpy                             1              Some(65)       50             0              42                  16                  0                   0                   
        MemCmp                             1              Some(74)       53             0              44                  16                  0                   0                   
        DispatchHostFunction               176            None           51920          0              295                 0                   0                   0                   
        VisitObject                        97             None           5820           0              60                  0                   0                   0                   
        ValSer                             1              Some(49)       230            389            221                 26                  242                 384                 
        ValDeser                           1              Some(103)      36050          19776          0                   44800               0                   24576               
        ComputeSha256Hash                  1              Some(193)      14210          0              3636                7013                0                   0                   
        ComputeEd25519PubKey               226            None           10038920       0              44420               0                   0                   0                   
        VerifyEd25519Sig                   1              Some(227)      714188         0              706689              4229                0                   0                   
        VmInstantiation                    1              Some(147)      469979         138403         417482              45712               132773              4903                
        VmCachedInstantiation              1              Some(147)      41870          70869          41142               634                 69472               1217                
        InvokeVmFunction                   47             None           91415          658            1945                0                   14                  0                   
        ComputeKeccak256Hash               1              Some(1)        6527           0              6481                5943                0                   0                   
        DecodeEcdsaCurve256Sig             1              None           711            0              711                 0                   0                   0                   
        RecoverEcdsaSecp256k1Key           1              None           2314804        181            2314804             0                   181                 0                   
        Int256AddSub                       1              None           4176           99             4176                0                   99                  0                   
        Int256Mul                          1              None           5771           99             5771                0                   99                  0                   
        Int256Div                          1              None           4680           99             4680                0                   99                  0                   
        Int256Pow                          1              None           10293          99             10293               0                   99                  0                   
        Int256Shift                        1              None           2100           99             2100                0                   99                  0                   
        ChaCha20DrawBytes                  1              Some(1)        1062           0              1059                502                 0                   0                   
        ParseWasmInstructions              1              Some(1)        73275          17614          73077               25410               17564               6457                
        ParseWasmFunctions                 1              Some(1)        4224           370            0                   540752              0                   47464               
        ParseWasmGlobals                   1              Some(1)        1377           104            0                   176363              0                   13420               
        ParseWasmTableEntries              1              Some(1)        234            49             0                   29989               0                   6285                
        ParseWasmTypes                     1              Some(1)        8292           505            0                   1061449             0                   64670               
        ParseWasmDataSegments              1              Some(1)        1854           227            0                   237336              0                   29074               
        ParseWasmElemSegments              1              Some(1)        2566           375            0                   328476              0                   48095               
        ParseWasmImports                   1              Some(1)        5483           806            0                   701845              0                   103229              
        ParseWasmExports                   1              Some(1)        3354           284            0                   429383              0                   36394               
        ParseWasmDataSegmentBytes          1              Some(1)        0              2              0                   28                  0                   257                 
        InstantiateWasmInstructions        1              None           43030          70704          43030               0                   70704               0                   
        InstantiateWasmFunctions           1              Some(1)        59             114            0                   7556                0                   14613               
        InstantiateWasmGlobals             1              Some(1)        83             53             0                   10711               0                   6833                
        InstantiateWasmTableEntries        1              Some(1)        25             8              0                   3300                0                   1025                
        InstantiateWasmTypes               1              None           0              0              0                   0                   0                   0                   
        InstantiateWasmDataSegments        1              Some(1)        179            1012           0                   23038               0                   129632              
        InstantiateWasmElemSegments        1              Some(1)        331            106            0                   42488               0                   13665               
        InstantiateWasmImports             1              Some(1)        6476           762            0                   828974              0                   97637               
        InstantiateWasmExports             1              Some(1)        2321           71             0                   297100              0                   9176                
        InstantiateWasmDataSegmentBytes    1              Some(1)        0              0              0                   14                  0                   126                 
        Sec1DecodePointUncompressed        1              None           1882           0              1882                0                   0                   0                   
        VerifyEcdsaSecp256r1Sig            1              None           3000906        0              3000906             0                   0                   0                   
        Bls12381EncodeFp                   1              None           661            0              661                 0                   0                   0                   
        Bls12381DecodeFp                   1              None           985            0              985                 0                   0                   0                   
        Bls12381G1CheckPointOnCurve        1              None           1934           0              1934                0                   0                   0                   
        Bls12381G1CheckPointInSubgroup     1              None           730510         0              730510              0                   0                   0                   
        Bls12381G2CheckPointOnCurve        1              None           5921           0              5921                0                   0                   0                   
        Bls12381G2CheckPointInSubgroup     1              None           1057822        0              1057822             0                   0                   0                   
        Bls12381G1ProjectiveToAffine       1              None           92642          0              92642               0                   0                   0                   
        Bls12381G2ProjectiveToAffine       1              None           100742         0              100742              0                   0                   0                   
        Bls12381G1Add                      1              None           7689           0              7689                0                   0                   0                   
        Bls12381G1Mul                      1              None           3110211        0              3110211             0                   0                   0                   
        Bls12381G1Msm                      1              Some(1)        3083017        111576         2347584             94135478            109494              266603              
        Bls12381MapFpToG1                  1              None           1020885        2776           1020885             0                   2776                0                   
        Bls12381HashToG1                   1              Some(1)        2638504        5896           2638451             6803                5896                0                   
        Bls12381G2Add                      1              None           25207          0              25207               0                   0                   0                   
        Bls12381G2Mul                      1              None           9836091        0              9836091             0                   0                   0                   
        Bls12381G2Msm                      1              Some(1)        9996543        221736         7663880             298580871           219654              266603              
        Bls12381MapFp2ToG2                 1              None           1856539        1672           1856539             0                   1672                0                   
        Bls12381HashToG2                   1              Some(1)        6315508        3960           6315452             7232                3960                0                   
        Bls12381Pairing                    1              Some(1)        15503174       75176          10558948            632860943           2204                9340474             
        Bls12381FrFromU256                 1              None           1994           0              1994                0                   0                   0                   
        Bls12381FrToU256                   1              None           1155           248            1155                0                   248                 0                   
        Bls12381FrAddSub                   1              None           74             0              74                  0                   0                   0                   
        Bls12381FrMul                      1              None           332            0              332                 0                   0                   0                   
        Bls12381FrPow                      1              Some(1)        1273           1              691                 74558               0                   128                 
        Bls12381FrInv                      1              None           35421          0              35421               0                   0                   0                   
        Bn254EncodeFp                      0              None           0              0              344                 0                   0                   0                   
        Bn254DecodeFp                      0              None           0              0              476                 0                   0                   0                   
        Bn254G1CheckPointOnCurve           0              None           0              0              904                 0                   0                   0                   
        Bn254G2CheckPointOnCurve           0              None           0              0              2811                0                   0                   0                   
        Bn254G2CheckPointInSubgroup        0              None           0              0              1706052             0                   0                   0                   
        Bn254G1ProjectiveToAffine          0              None           0              0              34237               0                   0                   0                   
        Bn254G1Add                         0              None           0              0              3623                0                   0                   0                   
        Bn254G1Mul                         0              None           0              0              1467330             0                   0                   0                   
        Bn254Pairing                       0              Some(0)        0              0              5263916             392472814           1821                6232546             
        Bn254FrFromU256                    0              None           0              0              2052                0                   0                   0                   
        Bn254FrToU256                      0              None           0              0              1133                0                   312                 0                   
        Bn254FrAddSub                      0              None           0              0              74                  0                   0                   0                   
        Bn254FrMul                         0              None           0              0              332                 0                   0                   0                   
        Bn254FrPow                         0              Some(0)        0              0              755                 68930               0                   0                   
        Bn254FrInv                         0              None           0              0              33151               0                   0                   0                   
        Bn254G1Msm                         0              Some(0)        0              0              1185193             41568084            73061               229779              
        MlDsa44DecodeVerifyingKey          0              None           0              0              849110              0                   24656               0                   
        MlDsa65DecodeVerifyingKey          0              None           0              0              1505271             0                   43088               0                   
        MlDsa87DecodeVerifyingKey          0              None           0              0              2625760             0                   73808               0                   
        MlDsa44DecodeSignature             0              None           0              0              37888               0                   4104                0                   
        MlDsa65DecodeSignature             0              None           0              0              47691               0                   5128                0                   
        MlDsa87DecodeSignature             0              None           0              0              66346               0                   7176                0                   
        VerifyMlDsa44Sig                   0              Some(0)        0              0              685165              6103                0                   0                   
        VerifyMlDsa65Sig                   0              Some(0)        0              0              983619              6103                0                   0                   
        VerifyMlDsa87Sig                   0              Some(0)        0              0              1437210             6102                0                   0                   
        ===============================================================================================================================================================================
        Internal details (diagnostics info, does not affect fees) 
        Total # times meter was called: 70
        Shadow cpu limit: 100000000; used: 72397051
        Shadow mem limit: 41943040; used: 747146
        ===============================================================================================================================================================================

    "#]];
    expected.assert_eq(&actual);

    assert_eq!(
        host.as_budget().get_cpu_insns_consumed()?,
        host.as_budget().get_shadow_cpu_insns_consumed()?
    );
    assert_eq!(
        host.as_budget().get_mem_bytes_consumed()?,
        host.as_budget().get_shadow_mem_bytes_consumed()?
    );

    Ok(())
}

// Invoke a contract through the production `invoke_function` entry, which
// pushes a `Frame::HostFunction` which owns the outermost VM's linear memory to
// be refunded (unlike `host.call`)
fn invoke_via_host_function(
    host: &Host,
    contract: AddressObject,
    func: &str,
    args: Vec<ScVal>,
) -> Result<ScVal, HostError> {
    let contract_id = host.contract_id_from_address(contract)?;
    host.invoke_function(HostFunction::InvokeContract(InvokeContractArgs {
        contract_address: ScAddress::Contract(contract_id),
        function_name: func.try_into().unwrap(),
        args: args.try_into().unwrap(),
    }))
}

#[test]
fn mem_refund_lowers_consumed_and_saturates() -> Result<(), HostError> {
    // A purely linear `MemAlloc` model (charge == input bytes) keeps the
    // arithmetic exact, and it is the only cost type with a non-zero model, so
    // nothing else perturbs `mem_bytes`.
    let host = Host::test_host()
        .test_budget(u64::MAX, u64::MAX)
        .enable_model(ContractCostType::MemAlloc, 0, 0, 0, 1);
    let budget = host.as_budget();

    budget.charge(ContractCostType::MemAlloc, Some(1000))?;
    budget.charge(ContractCostType::MemAlloc, Some(500))?;
    assert_eq!(budget.get_mem_bytes_net()?, 1500);
    assert_eq!(budget.get_mem_bytes_consumed()?, 1500); // peak

    // The refund lowers the net but leaves the peak (high-water mark) intact.
    budget.refund_mem_bytes(400)?;
    assert_eq!(budget.get_mem_bytes_net()?, 1100);
    assert_eq!(budget.get_mem_bytes_consumed()?, 1500);

    // Refunding more than is outstanding saturates the net at zero, never
    // underflows; the peak is still unaffected.
    budget.refund_mem_bytes(10_000)?;
    assert_eq!(budget.get_mem_bytes_net()?, 0);
    assert_eq!(budget.get_mem_bytes_consumed()?, 1500);
    Ok(())
}

#[test]
fn vm_linear_memory_refunded_on_teardown() -> Result<(), HostError> {
    let host = Host::test_host_with_recording_footprint();
    let contract = host.register_test_contract_wasm(ALLOC);
    // Linear `MemAlloc` model (charge == bytes), and a clean memory accounting
    // slate so the measurements below reflect only this invocation.
    let host =
        host.test_budget(u64::MAX, u64::MAX)
            .enable_model(ContractCostType::MemAlloc, 0, 0, 0, 1);
    host.as_budget().reset_tracker()?;

    let res = invoke_via_host_function(&host, contract, "sum", vec![ScVal::U32(128)])?;
    assert_eq!(res, ScVal::U32(8128));

    let (net, peak, linear_mem, memalloc_charged) = host.with_budget(|budget| {
        Ok((
            budget.get_mem_bytes_net()?,
            budget.get_mem_bytes_consumed()?,
            budget.get_wasm_mem_alloc()?,
            budget.get_tracker(ContractCostType::MemAlloc)?.mem,
        ))
    })?;

    // The VM really did allocate (and grow) linear memory.
    assert!(linear_mem > 0);
    // Under this 1-byte-per-byte model the VM's whole linear-memory charge is
    // `linear_mem`, and it is refunded from the net at frame pop: what remains
    // counted in the net is exactly the non-VM `MemAlloc`.
    assert_eq!(net + linear_mem, memalloc_charged);
    // The peak (what a caller must provision) still reflects the transient VM
    // memory and sits above the refunded net.
    assert!(peak >= linear_mem);
    assert!(net < peak);
    Ok(())
}

#[test]
fn cross_contract_call_refunds_all_vm_linear_memory() -> Result<(), HostError> {
    let host = Host::test_host_with_recording_footprint();
    let invoker = host.register_test_contract_wasm(INVOKE_CONTRACT);
    let adder = host.register_test_contract_wasm(ADD_I32);
    let host =
        host.test_budget(u64::MAX, u64::MAX)
            .enable_model(ContractCostType::MemAlloc, 0, 0, 0, 1);
    host.as_budget().reset_tracker()?;

    // `add_with(5, 6, adder)` makes INVOKE_CONTRACT call adder.add(5, 6).
    let adder_id = host.contract_id_from_address(adder)?;
    let res = invoke_via_host_function(
        &host,
        invoker,
        "add_with",
        vec![
            ScVal::I32(5),
            ScVal::I32(6),
            ScVal::Address(ScAddress::Contract(adder_id)),
        ],
    )?;
    assert_eq!(res, ScVal::I32(11));

    let (net, peak, linear_mem, memalloc_charged) = host.with_budget(|budget| {
        Ok((
            budget.get_mem_bytes_net()?,
            budget.get_mem_bytes_consumed()?,
            budget.get_wasm_mem_alloc()?,
            budget.get_tracker(ContractCostType::MemAlloc)?.mem,
        ))
    })?;

    assert!(linear_mem > 0);
    // Total refunded from the net across both frames equals the combined VM
    // linear memory.
    assert_eq!(net + linear_mem, memalloc_charged);
    // The peak still reflects both VMs' linear memory, above the refunded net.
    assert!(peak >= linear_mem);
    assert!(net < peak);
    Ok(())
}

#[test]
fn metered_clone_of_mutably_borrowed_refcell_is_an_error() {
    let budget = Budget::default();
    let cell = RefCell::new(vec![1u64, 2, 3]);
    assert_eq!(cell.metered_clone(&budget).unwrap(), cell);

    let _borrowed = cell.borrow_mut();
    assert!(HostError::result_matches_err(
        cell.metered_clone(&budget),
        (ScErrorType::Context, ScErrorCode::InternalError)
    ));
}

fn external_ref(owner: u8, tag: &[u8]) -> ContractExecutable {
    ContractExecutable::ExternalRef(ContractExecutableExternalRef {
        executable_owner: ScAddress::Contract(ContractId(Hash([owner; 32]))),
        tag: ScString(tag.to_vec().try_into().unwrap()),
    })
}

fn tag_of(len: usize, last: u8) -> Vec<u8> {
    let mut tag = vec![b'A'; len];
    if let Some(last_byte) = tag.last_mut() {
        *last_byte = last;
    }
    tag
}

#[test]
fn test_external_ref_compare_charges_tag_bytes() {
    let len = 64;
    let a = external_ref(7, &tag_of(len, b'x'));
    let b = external_ref(7, &tag_of(len, b'y'));
    let host = Host::test_host();

    assert_eq!(host.as_budget().compare(&a, &b).unwrap(), Ordering::Less);
    // The executable itself, then the owner, then the tag bytes.
    assert_eq!(
        host.as_budget()
            .get_tracker(ContractCostType::MemCmp)
            .unwrap()
            .inputs,
        Some(
            <ContractExecutable as DeclaredSizeForMetering>::DECLARED_SIZE
                + <ScAddress as DeclaredSizeForMetering>::DECLARED_SIZE
                + len as u64
        )
    );
}

#[test]
fn test_external_ref_clone_charges_tag_bytes() {
    let short_len = 8;
    let long_len = 64;
    let short = external_ref(7, &tag_of(short_len, b'x'));
    let long = external_ref(7, &tag_of(long_len, b'x'));
    let host = Host::test_host();

    short.metered_clone(host.as_budget()).unwrap();
    let short_mem_alloc = host
        .as_budget()
        .get_tracker(ContractCostType::MemAlloc)
        .unwrap()
        .inputs
        .unwrap();

    host.as_budget().reset_tracker().unwrap();
    long.metered_clone(host.as_budget()).unwrap();
    let long_mem_alloc = host
        .as_budget()
        .get_tracker(ContractCostType::MemAlloc)
        .unwrap()
        .inputs
        .unwrap();

    assert_eq!(
        long_mem_alloc,
        short_mem_alloc + (long_len - short_len) as u64
    );
}

fn create_args(executable: ContractExecutable) -> CreateContractArgs {
    CreateContractArgs {
        contract_id_preimage: ContractIdPreimage::Address(ContractIdPreimageFromAddress {
            address: ScAddress::Contract(ContractId(Hash([1; 32]))),
            salt: Uint256([2; 32]),
        }),
        executable,
    }
}

fn create_args_v2(executable: ContractExecutable) -> CreateContractArgsV2 {
    let args = create_args(executable);
    CreateContractArgsV2 {
        contract_id_preimage: args.contract_id_preimage,
        executable: args.executable,
        constructor_args: Default::default(),
    }
}

#[test]
fn test_executable_compare_matches_derived_ord() {
    let executables = vec![
        ContractExecutable::Wasm(Hash([0; 32])),
        ContractExecutable::Wasm(Hash([9; 32])),
        ContractExecutable::StellarAsset,
        external_ref(7, b""),
        external_ref(7, b"a"),
        external_ref(7, b"ab"),
        external_ref(7, b"abc"),
        external_ref(7, b"abd"),
        external_ref(7, b"b"),
        external_ref(8, b""),
        external_ref(8, b"abc"),
        ContractExecutable::ExternalRef(ContractExecutableExternalRef {
            executable_owner: ScAddress::Account(AccountId(PublicKey::PublicKeyTypeEd25519(
                Uint256([7; 32]),
            ))),
            tag: ScString(b"abc".to_vec().try_into().unwrap()),
        }),
    ];
    let host = Host::test_host();
    let budget = host.as_budget();
    for a in &executables {
        for b in &executables {
            assert_eq!(budget.compare(a, b).unwrap(), a.cmp(b), "{a:?} vs {b:?}");
            let (va, vb) = (create_args(a.clone()), create_args(b.clone()));
            assert_eq!(budget.compare(&va, &vb).unwrap(), va.cmp(&vb));
            let (va, vb) = (create_args_v2(a.clone()), create_args_v2(b.clone()));
            assert_eq!(budget.compare(&va, &vb).unwrap(), va.cmp(&vb));
        }
    }
}
