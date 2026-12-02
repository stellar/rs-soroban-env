/// This module contains functionality to invoke host functions in embedder
/// environments using a clean host instance.
/// Also contains helpers for processing the ledger changes caused by these
/// host functions.
use std::{cmp::max, rc::Rc};

#[cfg(any(test, feature = "recording_mode"))]
use crate::storage::SnapshotSource;
#[cfg(any(test, feature = "recording_mode"))]
use crate::{
    auth::RecordedAuthPayload,
    storage::is_persistent_key,
    xdr::{
        ContractEvent, ReadXdr, ScBytes, ScMap, ScMapEntry, ScSymbol, ScVal, ScVec,
        SorobanAddressCredentials, SorobanCredentials, WriteXdr,
    },
};
use crate::{
    budget::{AsBudget, Budget},
    crypto::sha256_hash_from_bytes,
    events::Events,
    fees::LedgerEntryRentChange,
    host::{
        metered_clone::{MeteredAlloc, MeteredClone, MeteredContainer, MeteredIterator},
        metered_xdr::{metered_from_xdr_with_budget, metered_write_xdr},
        TraceHook,
    },
    storage::{AccessType, Footprint, FootprintMap, Storage, StorageMap},
    xdr::{
        AccountId, ContractCostType, ContractDataDurability, ContractEventType, DiagnosticEvent,
        HostFunction, LedgerEntry, LedgerEntryData, LedgerEntryType, LedgerFootprint, LedgerKey,
        ScErrorCode, ScErrorType, SorobanAuthorizationEntry, SorobanResources,
    },
    DiagnosticLevel, Error, Host, HostError, LedgerInfo, MeteredOrdMap,
};
use crate::{host::ledger_entry::LazyLedgerEntry, vm::wasm_module_memory_cost};
use crate::{ledger_info::get_key_durability, ModuleCache};

type RestoredKeySet = MeteredOrdMap<Rc<LedgerKey>, (), Budget>;

/// Additional information about a ledger entry that is subject to TTL.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct TtlLedgerEntryMeta {
    pub live_until_ledger: u32,
    pub entry_size_for_rent: u32,
}

/// Result of invoking a single host function prepared for embedder consumption.
pub struct InvokeHostFunctionResult {
    /// Result value of the function, encoded `ScVal` XDR on success, or error.
    pub encoded_invoke_result: Result<Vec<u8>, HostError>,
    /// All the ledger changes caused by this invocation, including no-ops.
    /// This contains an entry for *every* item in the input footprint, even if
    /// it wasn't modified at all.
    ///
    /// Read-only entry can only have their live until ledger increased.
    /// Read-write entries can be modified arbitrarily or removed.
    ///
    /// Empty when invocation fails.
    pub ledger_changes: Vec<LedgerEntryChange>,
    /// All the events that contracts emitted during invocation, encoded as
    /// `ContractEvent` XDR.
    ///
    /// Empty when invocation fails.
    pub encoded_contract_events: Vec<Vec<u8>>,
}

/// Result of invoking a single host function prepared for embedder consumption.
#[cfg(any(test, feature = "recording_mode"))]
pub struct InvokeHostFunctionRecordingModeResult {
    /// Result value of the invoked function or error returned for invocation.
    pub invoke_result: Result<ScVal, HostError>,
    /// Resources recorded during the invocation, including the footprint.
    pub resources: SorobanResources,
    /// Indices of the entries in read-write footprint that are to be
    /// auto-restored when transaction is executed.
    ///
    /// Specifically, these are indices of ledger entry keys in
    /// `resources.footprint.read_write` vector. Thus additional care should
    /// be taken if the read-write footprint is re-arranged in any way (that
    /// shouldn't normally be necessary though).
    pub restored_rw_entry_indices: Vec<u32>,
    /// Authorization data, either passed through from the call (when provided),
    /// or recorded during the invocation.
    pub auth: Vec<SorobanAuthorizationEntry>,
    /// All the ledger changes caused by this invocation, including no-ops.
    ///
    /// Read-only entry can only have their live until ledger increased.
    /// Read-write entries can be modified arbitrarily or removed.
    ///
    /// Empty when invocation fails.
    pub ledger_changes: Vec<LedgerEntryChange>,
    /// All the events that contracts emitted during invocation.
    ///
    /// Empty when invocation fails.
    pub contract_events: Vec<ContractEvent>,
    /// Size of the encoded contract events and the return value.
    /// Non-zero only when invocation has succeeded.
    pub contract_events_and_return_value_size: u32,
}

/// Represents a change of the ledger entry from 'old' value to the 'new' one.
/// Only contains the final value of the entry (if any) and some minimal
/// information about the old entry for convenience.
#[derive(Default)]
pub struct LedgerEntryChange {
    /// Whether the ledger entry is read-only, as defined by the footprint.
    pub read_only: bool,
    /// Entry key encoded as `LedgerKey` XDR.
    pub encoded_key: Vec<u8>,
    /// Size of the 'old' entry to use in the rent computations.
    /// This is the encoded entry XDR size plus the Wasm module memory cost for
    /// contract code entries.
    pub old_entry_size_bytes_for_rent: u32,
    /// New value of the ledger entry encoded as `LedgerEntry` XDR.
    /// Only set for non-removed, non-readonly values, otherwise `None`.
    pub encoded_new_value: Option<Vec<u8>>,
    /// Size of the 'new' entry to use in the rent computations.
    /// This is the encoded entry XDR size plus the Wasm module memory cost for
    /// contract code entries.
    pub new_entry_size_bytes_for_rent: u32,
    /// Change of the live until state of the entry.
    /// Only set for entries that have a TTL, otherwise `None`.
    pub ttl_change: Option<LedgerEntryLiveUntilChange>,
}
/// Represents the live until-related state of the entry.
#[derive(Debug, Eq, PartialEq, Clone)]
pub struct LedgerEntryLiveUntilChange {
    /// Hash of the LedgerKey for the entry that this live until ledger change is tied to
    pub key_hash: Vec<u8>,
    /// Durability of the entry.    
    pub durability: ContractDataDurability,
    /// Type of the entry.
    pub entry_type: LedgerEntryType,
    /// Live until ledger of the old entry.
    pub old_live_until_ledger: u32,
    /// Live until ledger of the new entry. Guaranteed to always be greater than
    /// or equal to `old_live_until_ledger`.
    pub new_live_until_ledger: u32,
}

// Builds a set for metered lookups of keys for entries that were restored from
// the archived state.
// This returns an `Option` instead of an empty set because most of the
// invocations won't have this populated and it makes sense to not run
// unnecessary metered work for them (even empty map lookups have some cost
// charged).
fn build_restored_key_set(
    budget: &Budget,
    resources: &SorobanResources,
    restored_rw_entry_indices: &[u32],
) -> Result<Option<RestoredKeySet>, HostError> {
    if restored_rw_entry_indices.is_empty() {
        return Ok(None);
    }
    let rw_footprint = &resources.footprint.read_write;
    let mut key_set = RestoredKeySet::default();
    for e in restored_rw_entry_indices {
        key_set = key_set.insert(
            Rc::new(
                rw_footprint
                    .get(*e as usize)
                    .ok_or_else(storage_internal_error)?
                    .metered_clone(budget)?,
            ),
            (),
            budget,
        )?;
    }
    Ok(Some(key_set))
}

fn saturating_usize_to_u32(value: usize) -> u32 {
    value.try_into().unwrap_or(u32::MAX)
}

fn saturating_u64_to_u32(value: u64) -> u32 {
    value.try_into().unwrap_or(u32::MAX)
}

fn storage_internal_error() -> HostError {
    HostError::from(Error::from_type_and_code(
        ScErrorType::Storage,
        ScErrorCode::InternalError,
    ))
}

fn context_internal_error() -> HostError {
    HostError::from(Error::from_type_and_code(
        ScErrorType::Context,
        ScErrorCode::InternalError,
    ))
}

/// Trait providing the live-until ledger for a given ledger entry key.
trait EntryTTLSource {
    /// Returns the live-until ledger for the entry if it exists. The outer
    /// `None` means the entry doesn't exist; the inner `None` means the entry
    /// exists but has no TTL.
    fn get_live_until_ledger(
        &self,
        key: &LedgerKey,
        budget: &Budget,
    ) -> Result<Option<Option<u32>>, HostError>;
}

/// Returns the difference between the `storage` and its initial snapshot as
/// `LedgerEntryChanges`.
/// Returns an entry for every item in `storage` footprint.
#[allow(clippy::too_many_arguments)]
fn get_ledger_changes<S: EntryTTLSource + ?Sized>(
    budget: &Budget,
    storage: &Storage,
    init_source: &S,
    footprint: &LedgerFootprint,
    initial_entry_sizes_for_rent: &[Option<u32>],
    min_live_until_ledger: u32,
    restored_keys: &Option<RestoredKeySet>,
    #[cfg(any(test, feature = "recording_mode"))] current_ledger_seq: u32,
) -> Result<Vec<LedgerEntryChange>, HostError> {
    // We return any invariant errors here as internal errors, as they would
    // typically mean inconsistency between storage and snapshot that shouldn't
    // happen in embedder environments, or simply fundamental invariant bugs.
    let footprint_len = footprint
        .read_only
        .len()
        .saturating_add(footprint.read_write.len());
    if footprint_len != initial_entry_sizes_for_rent.len() {
        return Err(storage_internal_error());
    }

    // Skip metering the allocation here for simplicity, the cost is bounded by
    // per entry work.
    let mut changes = Vec::with_capacity(footprint_len);
    let keys = footprint
        .read_only
        .as_slice()
        .iter()
        .map(|key| (AccessType::ReadOnly, key))
        .chain(
            footprint
                .read_write
                .as_slice()
                .iter()
                .map(|key| (AccessType::ReadWrite, key)),
        );
    for ((access_type, key), initial_entry_size_for_rent) in
        keys.zip(initial_entry_sizes_for_rent.iter().copied())
    {
        let Some(maybe_new_entry_with_live_until_ledger) =
            storage.map.get::<LedgerKey>(key, budget)?
        else {
            continue;
        };
        let mut entry_change = LedgerEntryChange::default();
        metered_write_xdr(budget, key, &mut entry_change.encoded_key)?;
        let durability = get_key_durability(key);

        if let Some(durability) = durability {
            let key_hash = sha256_hash_from_bytes(entry_change.encoded_key.as_slice(), budget)?;
            entry_change.ttl_change = Some(LedgerEntryLiveUntilChange {
                key_hash,
                entry_type: key.discriminant(),
                durability,
                old_live_until_ledger: 0,
                new_live_until_ledger: 0,
            });
        }
        let maybe_old_entry_live_until_ledger = init_source.get_live_until_ledger(key, budget)?;
        // The following block is a bit involved because we need to synchronize
        // a few optional values, but the logic is straightforward: if entry
        // existed and had TTL, then it must also have an initial entry size for
        // rent.
        // Entry may not have existed previously, or it might have existed but
        // had no TTL, in both cases we shouldn't have an initial entry size
        // for rent.
        if let Some(maybe_live_until_ledger) = maybe_old_entry_live_until_ledger {
            // Make sure that we only have TTL and size for rent at the same
            // time.
            if initial_entry_size_for_rent.is_some() != maybe_live_until_ledger.is_some() {
                return Err(storage_internal_error());
            }
            if let Some(ref mut ttl_change) = &mut entry_change.ttl_change {
                entry_change.old_entry_size_bytes_for_rent =
                    initial_entry_size_for_rent.ok_or_else(storage_internal_error)?;
                ttl_change.old_live_until_ledger =
                    maybe_live_until_ledger.ok_or_else(storage_internal_error)?;
                // In recording mode we might encounter ledger changes that have an expired 'old'
                // entry. In that case we should treat it as non-existent instead.
                // Note, that this should only be necessary for the temporary
                // entries, the auto-restored persistent entries are handled below
                // via `restored_keys` check.
                #[cfg(any(test, feature = "recording_mode"))]
                if ttl_change.old_live_until_ledger < current_ledger_seq {
                    ttl_change.old_live_until_ledger = 0;
                    entry_change.old_entry_size_bytes_for_rent = 0;
                }
            }
        } else if initial_entry_size_for_rent.is_some() {
            // Entry didn't exist previously, but we have an initial entry size
            // for rent, which is an invariant violation.
            return Err(storage_internal_error());
        }

        if let Some((_, maybe_new_live_until_ledger)) = maybe_new_entry_with_live_until_ledger {
            if let Some(ref mut ttl_change) = &mut entry_change.ttl_change {
                // Never reduce the final live until ledger.
                ttl_change.new_live_until_ledger = max(
                    maybe_new_live_until_ledger.ok_or_else(storage_internal_error)?,
                    ttl_change.old_live_until_ledger,
                );
            }
        }
        match access_type {
            AccessType::ReadOnly => {
                entry_change.read_only = true;
            }
            AccessType::ReadWrite => {
                if let Some((entry, _)) = maybe_new_entry_with_live_until_ledger {
                    let entry = entry.decoded(budget)?;
                    let mut entry_buf = vec![];
                    metered_write_xdr(budget, entry.as_ref(), &mut entry_buf)?;
                    entry_change.new_entry_size_bytes_for_rent = entry_size_for_rent(
                        budget,
                        &entry,
                        saturating_usize_to_u32(entry_buf.len()),
                    )?;
                    entry_change.encoded_new_value = Some(entry_buf);

                    if let Some(restored_keys) = &restored_keys {
                        if restored_keys.contains_key::<LedgerKey>(key, budget)? {
                            entry_change.old_entry_size_bytes_for_rent = 0;
                            if let Some(ref mut ttl_change) = &mut entry_change.ttl_change {
                                ttl_change.old_live_until_ledger = 0;
                                ttl_change.new_live_until_ledger =
                                    max(ttl_change.new_live_until_ledger, min_live_until_ledger);
                            }
                        }
                    }
                }
            }
        }
        changes.push(entry_change);
    }
    Ok(changes)
}

/// Creates ledger changes for entries that don't exist in the storage.
///
/// In recording mode it's possible to have discrepancies between the storage
/// and the footprint. Specifically, if an entry is only accessed from a
/// function that has failed and had its failure handled gracefully (via
/// `try_call`), then the storage map will get rolled back and the access will
/// only be recorded in the footprint. However, we still need to account for
/// these in the ledger entry changes, as downstream consumers (simulation) rely
/// on that to determine the fees.
///
/// This doesn't resemble anything in the enforcing mode, so use the shadow
/// budget for this.
#[cfg(any(test, feature = "recording_mode"))]
fn add_footprint_only_ledger_changes(
    budget: &Budget,
    storage: &Storage,
    changes: &mut Vec<LedgerEntryChange>,
) -> Result<(), HostError> {
    budget.with_observable_shadow_mode(|| {
        for (key, access_type) in storage.footprint.0.iter(budget)? {
            // We have to check if the entry exists in the internal storage map
            // because `has` check on storage affects the footprint.
            if storage.map.contains_key::<Rc<LedgerKey>>(key, budget)? {
                continue;
            }
            let mut entry_change = LedgerEntryChange::default();
            metered_write_xdr(budget, key.as_ref(), &mut entry_change.encoded_key)?;
            entry_change.read_only = matches!(*access_type, AccessType::ReadOnly);
            Vec::<LedgerEntryChange>::charge_bulk_init_cpy(1, budget)?;
            changes.push(entry_change);
        }
        Ok(())
    })
}

/// Extracts the rent-related changes from the provided ledger changes.
///
/// Only meaningful changes are returned (i.e. no-op changes are skipped).
///
/// Extracted changes can be used to compute the rent fee via `fees::compute_rent_fee`.
pub fn extract_rent_changes(ledger_changes: &[LedgerEntryChange]) -> Vec<LedgerEntryRentChange> {
    ledger_changes
        .iter()
        .filter_map(|entry_change| {
            // Rent changes are only relevant to non-removed entries with
            // a ttl.
            if let (Some(ttl_change), optional_encoded_new_value) =
                (&entry_change.ttl_change, &entry_change.encoded_new_value)
            {
                let new_size_bytes_for_rent = if optional_encoded_new_value.is_some() {
                    entry_change.new_entry_size_bytes_for_rent
                } else {
                    entry_change.old_entry_size_bytes_for_rent
                };

                // Skip the entry if 1. it is not extended and 2. the entry size has not increased
                if ttl_change.old_live_until_ledger >= ttl_change.new_live_until_ledger
                    && entry_change.old_entry_size_bytes_for_rent >= new_size_bytes_for_rent
                {
                    return None;
                }
                Some(LedgerEntryRentChange {
                    is_persistent: matches!(
                        ttl_change.durability,
                        ContractDataDurability::Persistent
                    ),
                    is_code_entry: matches!(ttl_change.entry_type, LedgerEntryType::ContractCode),
                    old_size_bytes: entry_change.old_entry_size_bytes_for_rent,
                    new_size_bytes: new_size_bytes_for_rent,
                    old_live_until_ledger: ttl_change.old_live_until_ledger,
                    new_live_until_ledger: ttl_change.new_live_until_ledger,
                })
            } else {
                None
            }
        })
        .collect()
}

/// Helper for computing the size of the ledger entry to be used in rent
/// computations.
///
/// This returns the provided XDR size plus the Wasm module memory cost for
/// contract code entries, and the provided XDR size otherwise.
///
/// Note, that this doesn't compute the XDR size because the recomputation
/// might be costly.
pub fn entry_size_for_rent(
    budget: &Budget,
    entry: &LedgerEntry,
    entry_xdr_size: u32,
) -> Result<u32, HostError> {
    let memory_cost = match &entry.data {
        LedgerEntryData::ContractCode(code_entry) => {
            saturating_u64_to_u32(wasm_module_memory_cost(
                budget,
                &code_entry.ext,
                saturating_usize_to_u32(code_entry.code.len()),
            )?)
        }
        _ => 0,
    };
    Ok(entry_xdr_size.saturating_add(memory_cost))
}

/// Invokes a host function within a fresh host instance.
///
/// This collects the necessary inputs as encoded XDR and returns the outputs
/// as encoded XDR as well. This is supposed to encapsulate all the metered
/// operations needed to invoke a host function, including the input/output
/// decoding/encoding.
///
/// In order to get clean budget metering data, a clean budget has to be
/// provided as an input. It can then be examined immediately after execution in
/// order to get the precise metering data. Budget is not reset in case of
/// errors.
///
/// This may only fail when budget is exceeded or if there is an internal error.
/// Host function invocation errors are stored within
///  `Ok(InvokeHostFunctionResult)`.
///
/// When diagnostics are enabled, we try to populate `diagnostic_events`
/// even if the `InvokeHostFunctionResult` fails for any reason.
/// Each input ledger entry is paired with TTL metadata when the entry has a
/// TTL. The entries must be provided in footprint order: `read_only` keys (in
/// their XDR order) followed by `read_write` keys, one item per footprint key. A
/// `None` entry means the corresponding key has no live ledger entry. The
/// encoded entry is held in its undecoded form and decoded lazily on first
/// access.
#[allow(clippy::too_many_arguments)]
pub fn invoke_host_function<T, I, LI>(
    budget: &Budget,
    enable_diagnostics: bool,
    encoded_host_fn: T,
    encoded_resources: T,
    restored_rw_entry_indices: &[u32],
    encoded_source_account: T,
    encoded_auth_entries: I,
    ledger_info: LedgerInfo,
    encoded_ledger_entries: LI,
    base_prng_seed: T,
    diagnostic_events: &mut Vec<DiagnosticEvent>,
    trace_hook: Option<TraceHook>,
    module_cache: Option<ModuleCache>,
) -> Result<InvokeHostFunctionResult, HostError>
where
    T: AsRef<[u8]>,
    I: ExactSizeIterator<Item = T>,
    LI: ExactSizeIterator<Item = (Option<T>, Option<TtlLedgerEntryMeta>)>,
{
    let _span0 = tracy_span!("invoke_host_function");

    let resources: SorobanResources =
        metered_from_xdr_with_budget(encoded_resources.as_ref(), &budget)?;
    let restored_keys = build_restored_key_set(&budget, &resources, &restored_rw_entry_indices)?;
    let footprint = build_storage_footprint_from_xdr(&budget, &resources.footprint)?;
    let current_ledger_seq = ledger_info.sequence_number;
    let min_live_until_ledger = ledger_info
        .min_live_until_ledger_checked(ContractDataDurability::Persistent)
        .ok_or_else(context_internal_error)?;
    let (storage_map, initial_entry_sizes_for_rent) = build_storage_map_from_xdr_ledger_entries(
        &budget,
        &resources.footprint,
        encoded_ledger_entries,
        current_ledger_seq,
        #[cfg(any(test, feature = "recording_mode"))]
        false,
    )?;

    let init_storage_map = storage_map.metered_clone(budget)?;

    let storage = Storage::with_enforcing_footprint_and_map(footprint, storage_map);
    let host = Host::with_storage_and_budget(storage, budget.clone());
    let have_trace_hook = trace_hook.is_some();
    if let Some(th) = trace_hook {
        host.set_trace_hook(Some(th))?;
    }
    let auth_entries = host.build_auth_entries_from_xdr(encoded_auth_entries)?;
    let host_function: HostFunction = host.metered_from_xdr(encoded_host_fn.as_ref())?;
    let source_account: AccountId = host.metered_from_xdr(encoded_source_account.as_ref())?;
    host.set_source_account(source_account)?;
    host.set_ledger_info(ledger_info)?;
    host.set_authorization_entries(auth_entries)?;
    let seed32: [u8; 32] = base_prng_seed.as_ref().try_into().map_err(|_| {
        host.err(
            ScErrorType::Context,
            ScErrorCode::InternalError,
            "base PRNG seed is not 32-bytes long",
            &[],
        )
    })?;
    host.set_base_prng_seed(seed32)?;
    if enable_diagnostics {
        host.set_diagnostic_level(DiagnosticLevel::Debug)?;
    }
    if let Some(module_cache) = module_cache {
        host.set_module_cache(module_cache)?;
    }
    let result = {
        let _span1 = tracy_span!("Host::invoke_function");
        host.invoke_function(host_function)
    };
    if have_trace_hook {
        host.set_trace_hook(None)?;
    }
    let (storage, events) = host.try_finish()?;
    if enable_diagnostics {
        extract_diagnostic_events(budget, &events, diagnostic_events);
    }
    let encoded_invoke_result = result.and_then(|res| {
        let mut encoded_result_sc_val = vec![];
        metered_write_xdr(&budget, &res, &mut encoded_result_sc_val).map(|_| encoded_result_sc_val)
    });
    if encoded_invoke_result.is_ok() {
        let ledger_changes = get_ledger_changes(
            &budget,
            &storage,
            &init_storage_map,
            &resources.footprint,
            &initial_entry_sizes_for_rent,
            min_live_until_ledger,
            &restored_keys,
            #[cfg(any(test, feature = "recording_mode"))]
            current_ledger_seq,
        )?;
        let encoded_contract_events = encode_contract_events(budget, &events)?;
        Ok(InvokeHostFunctionResult {
            encoded_invoke_result,
            ledger_changes,
            encoded_contract_events,
        })
    } else {
        Ok(InvokeHostFunctionResult {
            encoded_invoke_result,
            ledger_changes: vec![],
            encoded_contract_events: vec![],
        })
    }
}

#[cfg(any(test, feature = "recording_mode"))]
impl Host {
    // Serializes value to XDR, metered by the *shadow* budget.
    // The result of exceeding shadow budget is intentionally observable, as
    // this may only be used in recording mode for the serializations that are
    // not resembling the enforcing mode logic, but still need to happen and
    // thus metered.
    fn to_xdr_shadow_metered(&self, v: &impl WriteXdr) -> Result<Vec<u8>, HostError> {
        let budget = self.budget_ref();
        budget.with_observable_shadow_mode(|| {
            let mut buf = vec![];
            metered_write_xdr(budget, v, &mut buf)?;
            Ok(buf)
        })
    }

    fn xdr_roundtrip<T>(&self, v: &T) -> Result<T, HostError>
    where
        T: WriteXdr + ReadXdr,
    {
        self.metered_from_xdr(self.to_xdr_shadow_metered(v)?.as_slice())
    }
}

#[cfg(any(test, feature = "recording_mode"))]
fn storage_footprint_to_ledger_footprint(
    budget: &Budget,
    footprint: &Footprint,
) -> Result<LedgerFootprint, HostError> {
    budget.with_observable_shadow_mode(|| {
        // The total size of both key vectors is exactly the footprint size, so
        // charge for the allocation of both at once.
        Vec::<LedgerKey>::charge_bulk_init_cpy(footprint.0.len() as u64, budget)?;
        let mut read_only: Vec<LedgerKey> = vec![];
        let mut read_write: Vec<LedgerKey> = vec![];
        for (key, access_type) in footprint.0.iter(budget)? {
            let key = key.as_ref().metered_clone(budget)?;
            match access_type {
                AccessType::ReadOnly => read_only.push(key),
                AccessType::ReadWrite => read_write.push(key),
            }
        }
        Ok(LedgerFootprint {
            read_only: read_only.try_into().map_err(|_| storage_internal_error())?,
            read_write: read_write
                .try_into()
                .map_err(|_| storage_internal_error())?,
        })
    })
}

/// Builds a stand-in for the signature that a recorded authorization entry
/// will carry once it is signed, so that decoding the recorded entry costs
/// about what decoding the signed one will.
///
/// Decoding is charged by the number of XDR items read, not by the number of
/// bytes, so the stand-in has the structure of real signatures rather than
/// just their size: a vector of `{public_key, signature}` maps, which is what
/// classic accounts use. Three of them over-estimate the common case of a
/// single signature.
#[cfg(any(test, feature = "recording_mode"))]
fn emulated_signature(budget: &Budget) -> Result<ScVal, HostError> {
    const EMULATED_SIGNATURE_COUNT: usize = 3;
    const PUBLIC_KEY: (&str, usize) = ("public_key", 32);
    const SIGNATURE: (&str, usize) = ("signature", 64);

    budget.with_observable_shadow_mode(|| {
        let bytes_per_signature =
            PUBLIC_KEY.0.len() + PUBLIC_KEY.1 + SIGNATURE.0.len() + SIGNATURE.1;
        Vec::<ScVal>::charge_bulk_init_cpy(EMULATED_SIGNATURE_COUNT as u64, budget)?;
        Vec::<ScMapEntry>::charge_bulk_init_cpy(2 * EMULATED_SIGNATURE_COUNT as u64, budget)?;
        Vec::<u8>::charge_bulk_init_cpy(
            (EMULATED_SIGNATURE_COUNT * bytes_per_signature) as u64,
            budget,
        )?;

        let field = |(name, len): (&str, usize)| -> Result<ScMapEntry, HostError> {
            Ok(ScMapEntry {
                key: ScVal::Symbol(ScSymbol(name.try_into()?)),
                val: ScVal::Bytes(ScBytes(vec![0_u8; len].try_into()?)),
            })
        };
        let signature = ScVal::Map(Some(ScMap(
            vec![field(PUBLIC_KEY)?, field(SIGNATURE)?].try_into()?,
        )));
        Ok(ScVal::Vec(Some(ScVec(
            vec![signature; EMULATED_SIGNATURE_COUNT].try_into()?,
        ))))
    })
}

#[cfg(any(test, feature = "recording_mode"))]
impl RecordedAuthPayload {
    fn into_auth_entry_with_emulated_signature(
        self,
        budget: &Budget,
        use_address_v2: bool,
    ) -> Result<SorobanAuthorizationEntry, HostError> {
        match (self.address, self.nonce) {
            (Some(address), Some(nonce)) => {
                let signature = emulated_signature(budget)?;
                let address_credentials = SorobanAddressCredentials {
                    address,
                    nonce,
                    signature_expiration_ledger: 0,
                    signature,
                };
                Ok(SorobanAuthorizationEntry {
                    credentials: if use_address_v2 {
                        SorobanCredentials::AddressV2(address_credentials)
                    } else {
                        SorobanCredentials::Address(address_credentials)
                    },
                    root_invocation: self.invocation,
                })
            }
            (None, None) => Ok(SorobanAuthorizationEntry {
                credentials: SorobanCredentials::SourceAccount,
                root_invocation: self.invocation,
            }),
            (_, _) => Err((ScErrorType::Auth, ScErrorCode::InternalError).into()),
        }
    }
}

#[cfg(any(test, feature = "recording_mode"))]
fn clear_signature(auth_entry: &mut SorobanAuthorizationEntry) {
    match &mut auth_entry.credentials {
        SorobanCredentials::Address(address_creds)
        | SorobanCredentials::AddressV2(address_creds) => {
            address_creds.signature = ScVal::Void;
        }
        SorobanCredentials::SourceAccount => {}
        SorobanCredentials::AddressWithDelegates(address_creds_with_delegates) => {
            address_creds_with_delegates.address_credentials.signature = ScVal::Void;
        }
    }
}

#[cfg(any(test, feature = "recording_mode"))]
#[derive(Clone, Copy, Debug, Eq, PartialEq, Hash)]
pub struct RecordingInvocationAuthParams {
    pub disable_non_root_auth: bool,
    pub use_address_v2: bool,
}

#[cfg(any(test, feature = "recording_mode"))]
impl RecordingInvocationAuthParams {
    pub const fn new(disable_non_root_auth: bool, use_address_v2: bool) -> Self {
        Self {
            disable_non_root_auth,
            use_address_v2,
        }
    }
}

#[cfg(any(test, feature = "recording_mode"))]
/// Defines the authorization mode for the `invoke_host_function_in_recording_mode`.
pub enum RecordingInvocationAuthMode {
    /// Use enforcing auth and pass the signed authorization entries to be used.
    Enforcing(Vec<SorobanAuthorizationEntry>),
    /// Use recording auth and determine whether non-root authorization is
    /// disabled, and whether recorded auth should use `AddressV2`
    /// credentials.
    Recording(RecordingInvocationAuthParams),
}

#[cfg(any(test, feature = "recording_mode"))]
impl RecordingInvocationAuthMode {
    /// Convenience constructor for recording auth mode.
    ///
    /// - `disable_non_root_auth`: when `true`, non-root authorization is not allowed during recording.
    /// - `use_address_v2`: when `true`, recorded authorization uses `AddressV2` credentials;
    ///   otherwise it uses `Address` credentials.
    pub const fn recording(disable_non_root_auth: bool, use_address_v2: bool) -> Self {
        Self::Recording(RecordingInvocationAuthParams::new(
            disable_non_root_auth,
            use_address_v2,
        ))
    }
}

/// Invokes a host function within a fresh host instance in 'recording' mode.
///
/// The purpose of recording mode is to measure the resources necessary for
/// the invocation to succeed in the 'enforcing' mode (i.e. via
/// `invoke_host_function`). The following information is recorded:
///
/// - Footprint - this is based on the ledger entries accessed.
/// - Read/write bytes - this is based on the sizes of ledger entries read
/// from the provided `ledger_snapshot`
/// - Authorization mode - when the input `auth_mode` is `None`, Host
/// switches to recording auth mode and fills the recorded data in the output.
/// When `auth_mode` is not `None`, the authorization is performed in
/// enforcing mode and entries from `auth_mode` are passed through to the
/// output.
/// - Instructions - this simply measures the instructions measured by the
/// provided `budget`. While this function makes the best effort to emulate
/// the work performed by `invoke_host_function`, the measured value might
/// still be slightly lower than the actual value used during the enforcing
/// call. Typically this difference should be within 1% from the correct
/// value, but in scenarios where recording auth is used it might be
/// significantly higher (e.g. if the user uses multisig with classic
/// accounts or custom accounts - there is currently no way to emulate that
/// in recording auth mode).
///
/// The input `Budget` should normally be configured to match the network
/// limits. Exceeding the budget is the only error condition for this
/// function, otherwise we try to populate
/// `InvokeHostFunctionRecordingModeResult` as much as possible (e.g.
/// if host function invocation fails, we would still populate the resources).
///
/// When diagnostics are enabled, we try to populate `diagnostic_events`
/// even if the `InvokeHostFunctionResult` fails for any reason.
#[cfg(any(test, feature = "recording_mode"))]
#[allow(clippy::too_many_arguments)]
pub fn invoke_host_function_in_recording_mode(
    budget: &Budget,
    enable_diagnostics: bool,
    host_fn: &HostFunction,
    source_account: &AccountId,
    auth_mode: RecordingInvocationAuthMode,
    ledger_info: LedgerInfo,
    ledger_snapshot: Rc<dyn SnapshotSource>,
    base_prng_seed: [u8; 32],
    diagnostic_events: &mut Vec<DiagnosticEvent>,
) -> Result<InvokeHostFunctionRecordingModeResult, HostError> {
    let storage = Storage::with_recording_footprint(ledger_snapshot.clone());
    let host = Host::with_storage_and_budget(storage, budget.clone());
    let recording_auth = match &auth_mode {
        RecordingInvocationAuthMode::Recording(recording_auth) => Some(*recording_auth),
        RecordingInvocationAuthMode::Enforcing(_) => None,
    };
    let is_recording_auth = recording_auth.is_some();
    let ledger_seq = ledger_info.sequence_number;
    let min_live_until_ledger = ledger_info
        .min_live_until_ledger_checked(ContractDataDurability::Persistent)
        .ok_or_else(context_internal_error)?;
    let host_function = host.xdr_roundtrip(host_fn)?;
    let source_account: AccountId = host.xdr_roundtrip(source_account)?;
    host.set_source_account(source_account)?;
    host.set_ledger_info(ledger_info)?;
    host.set_base_prng_seed(base_prng_seed)?;

    match &auth_mode {
        RecordingInvocationAuthMode::Enforcing(auth_entries) => {
            // In the real enforcing mode the entries are decoded from XDR, this
            // clone is recording mode-only and thus is charged to the shadow
            // budget.
            let auth_entries =
                budget.with_observable_shadow_mode(|| auth_entries.metered_clone(budget))?;
            host.set_authorization_entries(auth_entries)?;
        }
        RecordingInvocationAuthMode::Recording(recording_auth) => {
            host.switch_to_recording_auth(recording_auth.disable_non_root_auth)?;
        }
    }

    if enable_diagnostics {
        host.set_diagnostic_level(DiagnosticLevel::Debug)?;
    }
    let invoke_result = host.invoke_function(host_function);
    let mut contract_events_and_return_value_size = 0_u32;
    if let Ok(res) = &invoke_result {
        let mut encoded_result_sc_val = vec![];
        metered_write_xdr(&budget, res, &mut encoded_result_sc_val)?;
        contract_events_and_return_value_size = contract_events_and_return_value_size
            .saturating_add(saturating_usize_to_u32(encoded_result_sc_val.len()));
    }

    let mut output_auth = if let RecordingInvocationAuthMode::Enforcing(auth_entries) = auth_mode {
        auth_entries
    } else {
        let use_address_v2 = recording_auth
            .ok_or_else(|| {
                host.err(
                    ScErrorType::Context,
                    ScErrorCode::InternalError,
                    "expected to have recording auth info in recording mode",
                    &[],
                )
            })?
            .use_address_v2;
        let recorded_auth = host.get_recorded_auth_payloads()?;
        budget.with_observable_shadow_mode(|| {
            recorded_auth
                .into_iter()
                .map(|a| a.into_auth_entry_with_emulated_signature(budget, use_address_v2))
                .metered_collect::<Result<Vec<SorobanAuthorizationEntry>, HostError>>(budget)
        })??
    };

    // Recording mode-only collection, so charge it to the shadow budget.
    let encoded_auth_entries = budget.with_observable_shadow_mode(|| {
        output_auth
            .iter()
            .map(|e| host.to_xdr_shadow_metered(e))
            .metered_collect::<Result<Vec<Vec<u8>>, HostError>>(budget)
    })??;
    let decoded_auth_entries = host.build_auth_entries_from_xdr(encoded_auth_entries.iter())?;
    if is_recording_auth {
        host.set_authorization_entries(decoded_auth_entries)?;
        for auth_entry in &mut output_auth {
            clear_signature(auth_entry);
        }
    }

    let (
        footprint,
        disk_read_bytes,
        restored_rw_entry_ids,
        restored_keys,
        initial_entry_sizes_for_rent,
    ) = host.with_mut_storage(|storage| {
        let footprint = storage_footprint_to_ledger_footprint(budget, &storage.footprint)?;
        let _footprint_from_xdr = build_storage_footprint_from_xdr(&budget, &footprint)?;

        let key_count = footprint.read_only.len() + footprint.read_write.len();
        let mut encoded_ledger_entries: Vec<(Option<Vec<u8>>, Option<TtlLedgerEntryMeta>)> =
            Vec::with_capacity(key_count);
        let mut disk_read_bytes = 0_u32;
        let mut restored_rw_entry_ids = vec![];
        let mut restored_keys = RestoredKeySet::default();

        // Process the footprint keys in the same `read_only` then
        // `read_write` order that `build_storage_map_from_ledger_entries`
        // consumes, producing one item per key. `rw_id` is the index into the
        // `read_write` vector (used by `restored_rw_entry_indices`).
        let footprint_keys = footprint
            .read_only
            .as_slice()
            .iter()
            .map(|lk| (None, lk))
            .chain(
                footprint
                    .read_write
                    .as_slice()
                    .iter()
                    .enumerate()
                    .map(|(rw_id, lk)| (Some(rw_id as u32), lk)),
            );
        for (rw_id, lk) in footprint_keys {
            let lk_rc = Rc::new(lk.clone());
            let entry_with_live_until = ledger_snapshot.get(&lk_rc)?;
            if let Some((le, maybe_live_until)) = entry_with_live_until {
                let encoded_le = host.to_xdr_shadow_metered(&*le)?;
                let mut maybe_ttl_meta = None;
                match &le.data {
                    LedgerEntryData::ContractData(_) | LedgerEntryData::ContractCode(_) => {
                        let live_until_ledger =
                            maybe_live_until.ok_or_else(storage_internal_error)?;
                        let entry_size_for_rent = entry_size_for_rent(
                            &budget,
                            &le,
                            saturating_usize_to_u32(encoded_le.len()),
                        )?;
                        maybe_ttl_meta = Some(TtlLedgerEntryMeta {
                            live_until_ledger,
                            entry_size_for_rent,
                        });
                        // Check if entry has been auto-restored (only
                        // persistent entries can be auto-restored).
                        if live_until_ledger < ledger_seq && is_persistent_key(lk) {
                            // Auto-restored entries are expected to be in the
                            // RW footprint.
                            let rw_id = rw_id.ok_or_else(storage_internal_error)?;
                            // Auto-restored entries are counted towards disk
                            // read bytes.
                            disk_read_bytes = disk_read_bytes
                                .saturating_add(saturating_usize_to_u32(encoded_le.len()));
                            restored_rw_entry_ids.push(rw_id);
                            restored_keys = restored_keys.insert(lk_rc.clone(), (), &budget)?;
                        }
                    }
                    _ => {
                        // Non-Soroban entries are counted towards disk read
                        // bytes.
                        disk_read_bytes = disk_read_bytes
                            .saturating_add(saturating_usize_to_u32(encoded_le.len()));
                    }
                }
                encoded_ledger_entries.push((Some(encoded_le), maybe_ttl_meta));
            } else {
                encoded_ledger_entries.push((None, None));
            }
        }

        let (init_storage, initial_entry_sizes_for_rent) =
            build_storage_map_from_xdr_ledger_entries(
                &budget,
                &footprint,
                encoded_ledger_entries.into_iter(),
                ledger_seq,
                true,
            )?;
        let _init_storage_clone = init_storage.metered_clone(budget)?;
        Ok((
            footprint,
            disk_read_bytes,
            restored_rw_entry_ids,
            restored_keys,
            initial_entry_sizes_for_rent,
        ))
    })?;
    let mut resources = SorobanResources {
        footprint,
        instructions: 0,
        disk_read_bytes,
        write_bytes: 0,
    };
    let _resources_roundtrip: SorobanResources =
        host.metered_from_xdr(host.to_xdr_shadow_metered(&resources)?.as_slice())?;
    let (storage, events) = host.try_finish()?;
    if enable_diagnostics {
        extract_diagnostic_events(budget, &events, diagnostic_events);
    }
    let restored_keys = if restored_keys.map.is_empty() {
        None
    } else {
        Some(restored_keys)
    };
    let (ledger_changes, contract_events) = if invoke_result.is_ok() {
        let mut ledger_changes = get_ledger_changes(
            &budget,
            &storage,
            ledger_snapshot.as_ref(),
            &resources.footprint,
            &initial_entry_sizes_for_rent,
            min_live_until_ledger,
            &restored_keys,
            ledger_seq,
        )?;
        // Add the keys that only exist in the footprint, but not in the
        // storage.
        add_footprint_only_ledger_changes(budget, &storage, &mut ledger_changes)?;

        let encoded_contract_events = encode_contract_events(budget, &events)?;
        for e in &encoded_contract_events {
            contract_events_and_return_value_size = contract_events_and_return_value_size
                .saturating_add(saturating_usize_to_u32(e.len()));
        }
        let contract_events: Vec<ContractEvent> = events
            .0
            .into_iter()
            .filter(|e| !e.failed_call && e.event.type_ != ContractEventType::Diagnostic)
            .map(|e| e.event)
            .collect();

        (ledger_changes, contract_events)
    } else {
        (vec![], vec![])
    };
    resources.instructions = saturating_u64_to_u32(budget.get_cpu_insns_consumed()?);
    for ledger_change in &ledger_changes {
        if !ledger_change.read_only {
            if let Some(new_entry) = &ledger_change.encoded_new_value {
                resources.write_bytes = resources
                    .write_bytes
                    .saturating_add(saturating_usize_to_u32(new_entry.len()));
            }
        }
    }

    Ok(InvokeHostFunctionRecordingModeResult {
        invoke_result,
        resources,
        restored_rw_entry_indices: restored_rw_entry_ids,
        auth: output_auth,
        ledger_changes,
        contract_events,
        contract_events_and_return_value_size,
    })
}

/// Encodes host events as `ContractEvent` XDR.
pub fn encode_contract_events(budget: &Budget, events: &Events) -> Result<Vec<Vec<u8>>, HostError> {
    let ce = events
        .0
        .iter()
        .filter(|e| !e.failed_call && e.event.type_ != ContractEventType::Diagnostic)
        .map(|e| {
            let mut buf = vec![];
            metered_write_xdr(budget, &e.event, &mut buf)?;
            Ok(buf)
        })
        .collect::<Result<Vec<Vec<u8>>, HostError>>()?;
    // Here we collect first then charge, so that the input size excludes the diagnostic events.
    // This means we may temporarily go over the budget limit but should be okay.
    Vec::<Vec<u8>>::charge_bulk_init_cpy(ce.len() as u64, budget)?;
    Ok(ce)
}

fn extract_diagnostic_events(
    budget: &Budget,
    events: &Events,
    diagnostic_events: &mut Vec<DiagnosticEvent>,
) {
    // Important: diagnostic events extraction must not be observable and must
    // not be fallible in order to not cause unintentional change in
    // transaction result. We still meter the extraction towards the shadow
    // budget, and just stop extraction if it's exceeded.
    budget.with_shadow_mode(|| {
        for event in &events.0 {
            Vec::<DiagnosticEvent>::charge_bulk_init_cpy(1, budget)?;
            diagnostic_events.push(DiagnosticEvent {
                in_successful_contract_call: !event.failed_call,
                event: event.event.metered_clone(budget)?,
            });
        }
        Ok(())
    });
}

fn build_storage_footprint_from_xdr(
    budget: &Budget,
    footprint: &LedgerFootprint,
) -> Result<Footprint, HostError> {
    let mut footprint_map = FootprintMap::new();

    for key in footprint.read_write.as_slice() {
        Storage::check_supported_ledger_key_type(key)?;
        footprint_map = footprint_map.insert(
            Rc::metered_new(key.metered_clone(budget)?, budget)?,
            AccessType::ReadWrite,
            budget,
        )?;
    }

    for key in footprint.read_only.as_slice() {
        Storage::check_supported_ledger_key_type(key)?;
        footprint_map = footprint_map.insert(
            Rc::metered_new(key.metered_clone(budget)?, budget)?,
            AccessType::ReadOnly,
            budget,
        )?;
    }
    Ok(Footprint(footprint_map))
}

fn build_storage_map_from_xdr_ledger_entries<T, LI>(
    budget: &Budget,
    footprint: &LedgerFootprint,
    encoded_ledger_entries: LI,
    ledger_num: u32,
    #[cfg(any(test, feature = "recording_mode"))] is_recording_mode: bool,
) -> Result<(StorageMap, Vec<Option<u32>>), HostError>
where
    T: AsRef<[u8]>,
    LI: ExactSizeIterator<Item = (Option<T>, Option<TtlLedgerEntryMeta>)>,
{
    let mut storage_map = StorageMap::new();
    let mut initial_entry_sizes_for_rent = Vec::with_capacity(encoded_ledger_entries.len());

    let key_count = footprint
        .read_only
        .len()
        .saturating_add(footprint.read_write.len());
    if key_count != encoded_ledger_entries.len() {
        return Err(storage_internal_error());
    }

    let footprint_keys = footprint
        .read_only
        .as_slice()
        .iter()
        .chain(footprint.read_write.as_slice().iter());

    for (key, (maybe_entry, maybe_ttl_meta)) in footprint_keys.zip(encoded_ledger_entries) {
        Storage::check_supported_ledger_key_type(key)?;
        let key_rc = Rc::metered_new(key.metered_clone(budget)?, budget)?;

        let maybe_entry_with_live_until = match maybe_entry {
            Some(entry_buf) => {
                let entry_bytes = entry_buf.as_ref();
                budget.charge(ContractCostType::MemAlloc, Some(entry_bytes.len() as u64))?;
                budget.charge(ContractCostType::MemCpy, Some(entry_bytes.len() as u64))?;
                let entry_bytes_rc: Rc<[u8]> = Rc::from(entry_bytes);
                let entry = Rc::metered_new(LazyLedgerEntry::from_encoded(entry_bytes_rc), budget)?;

                let durability = get_key_durability(key);

                match (maybe_ttl_meta, durability) {
                    // Entry with durability - must have TTL metadata.
                    (Some(ttl_meta), Some(_durability)) => {
                        // In the default host flow (i.e. enforcing storage only) we
                        // don't expect expired entries to ever appear in the
                        // storage map, so that's always an internal error.
                        #[cfg(not(any(test, feature = "recording_mode")))]
                        {
                            if ttl_meta.live_until_ledger < ledger_num {
                                return Err(storage_internal_error());
                            }
                            Some((entry, Some(ttl_meta.live_until_ledger)))
                        }

                        // In the recording mode we still compile both recording and
                        // enforcing functions, and we do allow expired entries in
                        // the recording mode.
                        #[cfg(any(test, feature = "recording_mode"))]
                        {
                            let expired = ttl_meta.live_until_ledger < ledger_num;
                            if !expired {
                                Some((entry, Some(ttl_meta.live_until_ledger)))
                            } else {
                                // In recording mode we only build storage map
                                // for the sake of budget accounting, so expired
                                // persistent entries are fine to include as is
                                // (they would've been auto-restored, but we
                                // don't need to emulate that here).
                                // Expired temp entries are just treated as
                                // non-existent.
                                if is_recording_mode {
                                    if _durability == ContractDataDurability::Temporary {
                                        None
                                    } else {
                                        Some((entry, Some(ttl_meta.live_until_ledger)))
                                    }
                                } else {
                                    // In enforcing mode we don't expect expired
                                    // entries.
                                    return Err(storage_internal_error());
                                }
                            }
                        }
                    }
                    // Entry with durability - must have no TTL metadata.
                    (None, None) => Some((entry, None)),
                    // Mismatch between durability and TTL metadata - this is an
                    // internal error.
                    _ => {
                        return Err(storage_internal_error());
                    }
                }
            }
            None => {
                if maybe_ttl_meta.is_some() {
                    return Err(storage_internal_error());
                }

                None
            }
        };
        initial_entry_sizes_for_rent.push(maybe_ttl_meta.map(|ttl| ttl.entry_size_for_rent));
        storage_map = storage_map.insert(key_rc, maybe_entry_with_live_until, budget)?;
    }

    Ok((storage_map, initial_entry_sizes_for_rent))
}

impl Host {
    fn build_auth_entries_from_xdr<T: AsRef<[u8]>, I: ExactSizeIterator<Item = T>>(
        &self,
        encoded_contract_auth_entries: I,
    ) -> Result<Vec<SorobanAuthorizationEntry>, HostError> {
        encoded_contract_auth_entries
            .map(|buf| self.metered_from_xdr::<SorobanAuthorizationEntry>(buf.as_ref()))
            .metered_collect::<Result<Vec<SorobanAuthorizationEntry>, HostError>>(
                self.as_budget(),
            )?
    }
}

impl EntryTTLSource for StorageMap {
    fn get_live_until_ledger(
        &self,
        key: &LedgerKey,
        budget: &Budget,
    ) -> Result<Option<Option<u32>>, HostError> {
        match self.get::<LedgerKey>(key, budget)? {
            Some(Some((_, live_until_ledger))) => Ok(Some(*live_until_ledger)),
            Some(None) => Ok(None),
            None => Ok(None),
        }
    }
}

#[cfg(any(test, feature = "recording_mode"))]
impl EntryTTLSource for dyn SnapshotSource {
    fn get_live_until_ledger(
        &self,
        key: &LedgerKey,
        _budget: &Budget,
    ) -> Result<Option<Option<u32>>, HostError> {
        let key = Rc::new(key.clone());
        match self.get(&key)? {
            Some((_, live_until_ledger)) => Ok(Some(live_until_ledger)),
            None => Ok(None),
        }
    }
}
