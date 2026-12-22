mod codec;

use codec::{
    decode_conf_change, decode_conf_state, decode_config, decode_entry, decode_hard_state,
    decode_message, decode_snapshot_meta, encode_conf_state, encode_entry, encode_hard_state,
    encode_message, encode_read_state, encode_role, encode_snapshot_meta, encode_soft_state,
    Reader, Writer,
};
use raft::eraftpb::{Entry, HardState, Message, Snapshot};
use raft::storage::MemStorage;
use raft::{RaftState, RawNode, Ready, SnapshotStatus, SoftState, StateRole, Storage};
use slog::{o, Discard, Logger};
use std::ffi::c_void;
use std::slice;
use std::sync::{Arc, RwLock};

#[derive(Clone)]
struct LocalStorage {
    mem: MemStorage,
    snap_meta: Arc<RwLock<Option<Snapshot>>>,
}

impl LocalStorage {
    fn new(cs: raft::eraftpb::ConfState) -> Self {
        Self {
            mem: MemStorage::new_with_conf_state(cs),
            snap_meta: Arc::new(RwLock::new(None)),
        }
    }

    fn set_snapshot_meta(&self, snap: Snapshot) {
        let idx = snap.get_metadata().index;
        *self.snap_meta.write().unwrap() = Some(snap);
        if idx > 0 {
            let _ = self.mem.wl().compact(idx);
        }
    }
}

impl Storage for LocalStorage {
    fn initial_state(&self) -> raft::Result<RaftState> {
        self.mem.initial_state()
    }

    fn entries(
        &self,
        low: u64,
        high: u64,
        max_size: impl Into<Option<u64>>,
        context: raft::GetEntriesContext,
    ) -> raft::Result<Vec<Entry>> {
        self.mem.entries(low, high, max_size, context)
    }

    fn term(&self, idx: u64) -> raft::Result<u64> {
        self.mem.term(idx)
    }

    fn first_index(&self) -> raft::Result<u64> {
        self.mem.first_index()
    }

    fn last_index(&self) -> raft::Result<u64> {
        self.mem.last_index()
    }

    fn snapshot(&self, request_index: u64, _to: u64) -> raft::Result<Snapshot> {
        if let Some(ref s) = *self.snap_meta.read().unwrap() {
            if s.get_metadata().index >= request_index {
                return Ok(s.clone());
            }
        }
        Err(raft::Error::Store(
            raft::StorageError::SnapshotTemporarilyUnavailable,
        ))
    }
}

struct PendingReady {
    rd: Ready,
    entries: Vec<Entry>,
    hs: Option<HardState>,
    snap: Option<Snapshot>,
}

struct RaftHandle {
    node: RawNode<LocalStorage>,
    pending: Option<PendingReady>,
    buf_committed: Vec<Entry>,
    buf_messages: Vec<Message>,
}

fn write_out(buf: Vec<u8>, out: *mut *mut u8, out_len: *mut usize) {
    let mut boxed = buf.into_boxed_slice();
    let len = boxed.len();
    let ptr = boxed.as_mut_ptr();
    std::mem::forget(boxed);
    unsafe {
        *out = ptr;
        *out_len = len;
    }
}

fn encode_err(tag: u8, msg: &str) -> Vec<u8> {
    let mut w = Writer::new();
    w.u8(tag);
    w.bytes(msg.as_bytes());
    w.buf
}

fn encode_not_leader(leader: u64) -> Vec<u8> {
    let mut w = Writer::new();
    w.u8(1);
    w.opt_u64(if leader == 0 { None } else { Some(leader) });
    w.buf
}

fn map_raft_err(node: &RawNode<LocalStorage>, err: raft::Error) -> Vec<u8> {
    match err {
        raft::Error::ConfigInvalid(s) => encode_err(0, &s),
        raft::Error::ProposalDropped => {
            if node.raft.state != StateRole::Leader {
                encode_not_leader(node.raft.leader_id)
            } else {
                encode_err(2, "proposal dropped")
            }
        }
        raft::Error::Store(e) => encode_err(4, &e.to_string()),
        other => encode_err(5, &other.to_string()),
    }
}

fn create_inner(req: &[u8]) -> Result<RaftHandle, Vec<u8>> {
    let mut r = Reader::new(req);
    let config = decode_config(&mut r).map_err(|e| encode_err(0, &e))?;
    let hs = decode_hard_state(&mut r).map_err(|e| encode_err(4, &e))?;
    let cs = decode_conf_state(&mut r).map_err(|e| encode_err(4, &e))?;
    let snap = if r.bool().map_err(|e| encode_err(4, &e))? {
        Some(decode_snapshot_meta(&mut r).map_err(|e| encode_err(4, &e))?)
    } else {
        None
    };
    let entries = r.list(decode_entry).map_err(|e| encode_err(4, &e))?;

    let store = LocalStorage::new(cs);
    {
        let mut wl = store.mem.wl();
        if let Some(ref s) = snap {
            wl.apply_snapshot(s.clone())
                .map_err(|e| encode_err(4, &e.to_string()))?;
        }
        if !entries.is_empty() {
            wl.append(&entries)
                .map_err(|e| encode_err(4, &e.to_string()))?;
        }
        wl.set_hardstate(hs);
    }
    if let Some(s) = snap {
        *store.snap_meta.write().unwrap() = Some(s);
    }

    let logger = Logger::root(Discard, o!());
    let node = RawNode::new(&config, store, &logger).map_err(|e| match e {
        raft::Error::ConfigInvalid(s) => encode_err(0, &s),
        other => encode_err(4, &other.to_string()),
    })?;
    Ok(RaftHandle {
        node,
        pending: None,
        buf_committed: Vec::new(),
        buf_messages: Vec::new(),
    })
}

fn call_inner(h: &mut RaftHandle, op: u8, req: &[u8]) -> Result<Vec<u8>, Vec<u8>> {
    let mut r = Reader::new(req);
    match op {
        1 => {
            h.node.tick();
            Ok(Vec::new())
        }
        2 => {
            let msg = decode_message(&mut r).map_err(|e| encode_err(5, &e))?;
            h.node.step(msg).map_err(|e| map_raft_err(&h.node, e))?;
            Ok(Vec::new())
        }
        3 => {
            let data = r.bytes().map_err(|e| encode_err(2, &e))?;
            if h.node.raft.state != StateRole::Leader {
                return Err(encode_not_leader(h.node.raft.leader_id));
            }
            h.node
                .propose(vec![], data)
                .map_err(|e| map_raft_err(&h.node, e))?;
            Ok(Vec::new())
        }
        4 => {
            let cc = decode_conf_change(&mut r).map_err(|e| encode_err(2, &e))?;
            if h.node.raft.state != StateRole::Leader {
                return Err(encode_not_leader(h.node.raft.leader_id));
            }
            if h.node.raft.pending_conf_index > h.node.raft.raft_log.applied {
                let mut w = Writer::new();
                w.u8(3);
                return Err(w.buf);
            }
            let ctx = cc.context.clone();
            h.node
                .propose_conf_change(ctx, cc)
                .map_err(|e| map_raft_err(&h.node, e))?;
            Ok(Vec::new())
        }
        5 => {
            let cc = decode_conf_change(&mut r).map_err(|e| encode_err(5, &e))?;
            let cs = h
                .node
                .apply_conf_change(&cc)
                .map_err(|e| map_raft_err(&h.node, e))?;
            h.node.mut_store().mem.wl().set_conf_state(cs.clone());
            let mut w = Writer::new();
            encode_conf_state(&mut w, &cs);
            Ok(w.buf)
        }
        6 => {
            let ctx = r.bytes().map_err(|e| encode_err(5, &e))?;
            h.node.read_index(ctx);
            Ok(Vec::new())
        }
        7 => {
            let id = r.u64().map_err(|e| encode_err(5, &e))?;
            h.node.report_unreachable(id);
            Ok(Vec::new())
        }
        8 => {
            let to = r.u64().map_err(|e| encode_err(5, &e))?;
            let ok = r.bool().map_err(|e| encode_err(5, &e))?;
            let st = if ok {
                SnapshotStatus::Finish
            } else {
                SnapshotStatus::Failure
            };
            h.node.report_snapshot(to, st);
            Ok(Vec::new())
        }
        9 => {
            let has = h.node.has_ready()
                || !h.buf_committed.is_empty()
                || !h.buf_messages.is_empty();
            let mut w = Writer::new();
            w.bool(has);
            Ok(w.buf)
        }
        10 => {
            let mut w = Writer::new();
            if h.node.has_ready() {
                let mut rd = h.node.ready();
                let mut messages = std::mem::take(&mut h.buf_messages);
                messages.extend(rd.take_messages());
                let persisted_messages = rd.take_persisted_messages();
                let mut committed = std::mem::take(&mut h.buf_committed);
                committed.extend(rd.take_committed_entries());
                let read_states = rd.take_read_states();
                let entries = rd.entries().to_vec();
                let hs = rd.hs().cloned();
                let snap = if !rd.snapshot().is_empty() {
                    Some(rd.snapshot().clone())
                } else {
                    None
                };
                let ss = rd.ss().map(|s| SoftState {
                    leader_id: s.leader_id,
                    raft_state: s.raft_state,
                });
                let must_sync = rd.must_sync();
                h.pending = Some(PendingReady {
                    rd,
                    entries: entries.clone(),
                    hs: hs.clone(),
                    snap: snap.clone(),
                });
                encode_ready(
                    &mut w,
                    ss.as_ref(),
                    hs.as_ref(),
                    &read_states,
                    &entries,
                    snap.as_ref(),
                    &committed,
                    &messages,
                    &persisted_messages,
                    must_sync,
                )?;
            } else {
                let messages = std::mem::take(&mut h.buf_messages);
                let committed = std::mem::take(&mut h.buf_committed);
                encode_ready(
                    &mut w,
                    None,
                    None,
                    &[],
                    &[],
                    None,
                    &committed,
                    &messages,
                    &[],
                    false,
                )?;
            }
            Ok(w.buf)
        }
        11 => {
            let _persisted_index = r.u64().map_err(|e| encode_err(5, &e))?;
            let _persisted_term = r.u64().map_err(|e| encode_err(5, &e))?;
            let applied_index = r.u64().map_err(|e| encode_err(5, &e))?;
            let compact_to = r.opt_u64().map_err(|e| encode_err(5, &e))?;
            let new_snap = if r.bool().map_err(|e| encode_err(4, &e))? {
                Some(decode_snapshot_meta(&mut r).map_err(|e| encode_err(4, &e))?)
            } else {
                None
            };
            if let Some(p) = h.pending.take() {
                {
                    let mut wl = h.node.mut_store().mem.wl();
                    if let Some(ref s) = p.snap {
                        wl.apply_snapshot(s.clone())
                            .map_err(|e| encode_err(4, &e.to_string()))?;
                    }
                    if !p.entries.is_empty() {
                        wl.append(&p.entries)
                            .map_err(|e| encode_err(4, &e.to_string()))?;
                    }
                    if let Some(hs) = p.hs {
                        wl.set_hardstate(hs);
                    }
                }
                if let Some(s) = p.snap {
                    *h.node.store().snap_meta.write().unwrap() = Some(s);
                }
                let mut light_rd = h.node.advance_append(p.rd);
                if let Some(commit) = light_rd.commit_index() {
                    h.node.mut_store().mem.wl().mut_hard_state().commit = commit;
                }
                h.buf_committed.extend(light_rd.take_committed_entries());
                h.buf_messages.extend(light_rd.take_messages());
            }
            if applied_index > h.node.raft.raft_log.applied {
                h.node.advance_apply_to(applied_index);
            }
            if let Some(s) = new_snap {
                h.node.store().set_snapshot_meta(s);
            } else if let Some(idx) = compact_to {
                let _ = h.node.mut_store().mem.wl().compact(idx);
            }
            Ok(Vec::new())
        }
        12 => {
            let st = h.node.status();
            let mut w = Writer::new();
            w.u64(st.id);
            encode_role(&mut w, st.ss.raft_state);
            w.opt_u64(if st.ss.leader_id == 0 {
                None
            } else {
                Some(st.ss.leader_id)
            });
            w.u64(st.hs.term);
            w.u64(st.hs.commit);
            w.u64(st.applied);
            Ok(w.buf)
        }
        13 => {
            let transferee = r.u64().map_err(|e| encode_err(5, &e))?;
            h.node.transfer_leader(transferee);
            Ok(Vec::new())
        }
        other => Err(encode_err(5, &format!("unknown op {other}"))),
    }
}

#[allow(clippy::too_many_arguments)]
fn encode_ready(
    w: &mut Writer,
    ss: Option<&SoftState>,
    hs: Option<&HardState>,
    read_states: &[raft::ReadState],
    entries: &[Entry],
    snap: Option<&Snapshot>,
    committed: &[Entry],
    messages: &[Message],
    persisted_messages: &[Message],
    must_sync: bool,
) -> Result<(), Vec<u8>> {
    match ss {
        None => w.bool(false),
        Some(s) => {
            w.bool(true);
            encode_soft_state(w, s);
        }
    }
    match hs {
        None => w.bool(false),
        Some(h) => {
            w.bool(true);
            encode_hard_state(w, h);
        }
    }
    w.u32(read_states.len() as u32);
    for rs in read_states {
        encode_read_state(w, rs);
    }
    w.u32(entries.len() as u32);
    for e in entries {
        encode_entry(w, e).map_err(|err| encode_err(5, &err))?;
    }
    match snap {
        None => w.bool(false),
        Some(s) => {
            w.bool(true);
            encode_snapshot_meta(w, s).map_err(|err| encode_err(5, &err))?;
        }
    }
    w.u32(committed.len() as u32);
    for e in committed {
        encode_entry(w, e).map_err(|err| encode_err(5, &err))?;
    }
    w.u32(messages.len() as u32);
    for m in messages {
        encode_message(w, m).map_err(|err| encode_err(5, &err))?;
    }
    w.u32(persisted_messages.len() as u32);
    for m in persisted_messages {
        encode_message(w, m).map_err(|err| encode_err(5, &err))?;
    }
    w.bool(must_sync);
    Ok(())
}

#[no_mangle]
pub extern "C" fn raft_ffi_create(
    req: *const u8,
    req_len: usize,
    out: *mut *mut u8,
    out_len: *mut usize,
) -> *mut c_void {
    let input = if req.is_null() || req_len == 0 {
        &[]
    } else {
        unsafe { slice::from_raw_parts(req, req_len) }
    };
    let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| create_inner(input)));
    match res {
        Ok(Ok(handle)) => {
            write_out(Vec::new(), out, out_len);
            Box::into_raw(Box::new(handle)) as *mut c_void
        }
        Ok(Err(err_buf)) => {
            write_out(err_buf, out, out_len);
            std::ptr::null_mut()
        }
        Err(_) => {
            write_out(encode_err(5, "raft-rs panicked in create"), out, out_len);
            std::ptr::null_mut()
        }
    }
}

#[no_mangle]
pub extern "C" fn raft_ffi_destroy(handle: *mut c_void) {
    if !handle.is_null() {
        let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| unsafe {
            drop(Box::from_raw(handle as *mut RaftHandle));
        }));
    }
}

#[no_mangle]
pub extern "C" fn raft_ffi_call(
    handle: *mut c_void,
    op: u8,
    req: *const u8,
    req_len: usize,
    out: *mut *mut u8,
    out_len: *mut usize,
) -> i32 {
    if handle.is_null() {
        write_out(encode_err(5, "null raft handle"), out, out_len);
        return 1;
    }
    let h = unsafe { &mut *(handle as *mut RaftHandle) };
    let input = if req.is_null() || req_len == 0 {
        &[]
    } else {
        unsafe { slice::from_raw_parts(req, req_len) }
    };
    let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| call_inner(h, op, input)));
    match res {
        Ok(Ok(buf)) => {
            write_out(buf, out, out_len);
            0
        }
        Ok(Err(err_buf)) => {
            write_out(err_buf, out, out_len);
            1
        }
        Err(_) => {
            write_out(encode_err(5, "raft-rs panicked in call"), out, out_len);
            1
        }
    }
}

#[no_mangle]
pub extern "C" fn raft_ffi_free_buf(ptr: *mut u8, len: usize) {
    if !ptr.is_null() && len > 0 {
        unsafe {
            drop(Vec::from_raw_parts(ptr, len, len));
        }
    }
}
