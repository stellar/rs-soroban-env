use crate::{
    budget::Budget,
    crypto::sha256_hash_from_bytes_raw,
    xdr::{
        ContractCostType, Error as XdrError, Limited, ReadXdr, ScBytes, ScErrorCode, ScErrorType,
        WriteXdr,
    },
    BytesObject, Host, HostError, DEFAULT_XDR_RW_LIMITS,
};
use std::io::{Cursor, Read, Write};

use super::ErrorHandler;

struct MeteredWrite<'a, W: Write> {
    budget: &'a Budget,
    w: &'a mut W,
}

impl<W> Write for MeteredWrite<'_, W>
where
    W: Write,
{
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        self.budget
            .charge(ContractCostType::ValSer, Some(buf.len() as u64))
            .map_err(Into::<std::io::Error>::into)?;
        self.w.write(buf)
    }

    fn flush(&mut self) -> std::io::Result<()> {
        self.w.flush()
    }
}

/// A conservative cap on the number of reads a single decode can make.
///
/// It exists for efficiency: reads are counted and charged once after the
/// decode, instead of invoking the budget on every read.
///
/// The largest Soroban ledger entry is 64 KiB and a read consumes roughly
/// three bytes or more, so a real decode makes at most ~25k reads and should
/// never hit this cap in practice.
///
/// Even if it did (say the entry size limit is raised), the most a decode can
/// under-budget by being charged late is ~15 MB, which is not exploitable.
pub(crate) const MAX_READS_PER_DECODE: u64 = 80_000;

/// Counts the reads the XDR decoder makes, and refuses to make more than
/// `max_reads` of them.
///
/// The decoder issues one read per XDR primitive (a tag, a length, an integer,
/// a byte string's body), so the number of reads tracks the number of decoded
/// items. That is what the overhead of a decode scales with: a 4-byte `Void`
/// fills the same 96-byte slot as any other `ScVal`, which the length of the
/// serialized bytes cannot tell. `ValDeser` is therefore charged on the read
/// count, once the decode is done and the count is known.
struct LimitedRead<'a> {
    inner: Cursor<&'a [u8]>,
    reads: u64,
    max_reads: u64,
}

impl LimitedRead<'_> {
    fn limit_exceeded(&self) -> bool {
        self.reads > self.max_reads
    }
}

impl Read for LimitedRead<'_> {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        self.reads = self.reads.saturating_add(1);
        if self.limit_exceeded() {
            // The decoder only sees an IO error; `metered_read_xdr` turns it
            // into a budget error.
            return Err(std::io::Error::other("too many reads in one XDR decode"));
        }
        self.inner.read(buf)
    }
}

fn metered_read_xdr<T: ReadXdr>(
    bytes: &[u8],
    budget: &Budget,
) -> Result<Result<T, XdrError>, HostError> {
    // Charge the input length as `MemAlloc` and `MemCpy` up front. It is the
    // upper bound for the decoded buffers (bytes and strings).
    let len = bytes.len() as u64;
    budget.charge(ContractCostType::MemAlloc, Some(len))?;
    budget.charge(ContractCostType::MemCpy, Some(len))?;

    let mut limits = DEFAULT_XDR_RW_LIMITS;
    limits.len = bytes.len();
    let reader = LimitedRead {
        inner: Cursor::new(bytes),
        reads: 0,
        max_reads: MAX_READS_PER_DECODE,
    };
    let mut r = Limited::new(reader, limits);
    let res = T::read_xdr_to_end(&mut r);

    let reader = r.inner;
    // Charge `ValDeser` with the number of reads.
    budget.charge(ContractCostType::ValDeser, Some(reader.reads))?;

    if reader.limit_exceeded() {
        // The reader stopped the decode. Return it as a budget error.
        return Err((ScErrorType::Budget, ScErrorCode::ExceededLimit).into());
    }

    Ok(res)
}

impl Host {
    pub fn metered_hash_xdr(&self, obj: &impl WriteXdr) -> Result<[u8; 32], HostError> {
        let _span = tracy_span!("hash xdr");
        let mut buf = vec![];
        metered_write_xdr(self.budget_ref(), obj, &mut buf)?;
        sha256_hash_from_bytes_raw(&buf, self)
    }

    pub fn metered_from_xdr<T: ReadXdr>(&self, bytes: &[u8]) -> Result<T, HostError> {
        let _span = tracy_span!("read xdr");
        self.map_err(metered_read_xdr(bytes, self.budget_ref())?)
    }

    pub(crate) fn metered_from_xdr_obj<T: ReadXdr>(
        &self,
        bytes: BytesObject,
    ) -> Result<T, HostError> {
        self.visit_obj(bytes, |hv: &ScBytes| self.metered_from_xdr(hv.as_slice()))
    }
}

pub fn metered_write_xdr(
    budget: &Budget,
    obj: &impl WriteXdr,
    w: &mut Vec<u8>,
) -> Result<(), HostError> {
    let _span = tracy_span!("write xdr");
    let mut w = Limited::new(MeteredWrite { budget, w }, DEFAULT_XDR_RW_LIMITS);
    // MeteredWrite above turned any budget failure into an IO error; we turn it
    // back to a budget failure here, since there's really no "IO error" that can
    // occur when writing to a Vec<u8>.
    obj.write_xdr(&mut w)
        .map_err(|_| (ScErrorType::Budget, ScErrorCode::ExceededLimit).into())
}

// Host-less metered XDR decoding.
// Prefer using `metered_from_xdr` when host is available for better error
// reporting.
pub fn metered_from_xdr_with_budget<T: ReadXdr>(
    bytes: &[u8],
    budget: &Budget,
) -> Result<T, HostError> {
    let _span = tracy_span!("read xdr with budget");
    metered_read_xdr(bytes, budget)?.map_err(Into::into)
}
