use prost::Message as ProstMessage;
use raft::eraftpb::{
    ConfChange, ConfChangeSingle, ConfChangeTransition, ConfChangeType, ConfChangeV2, ConfState,
    Entry, EntryType, HardState, Message, MessageType, Snapshot, SnapshotMetadata,
};
use raft::{Config, ReadOnlyOption, ReadState, SoftState, StateRole};

pub struct Reader<'a> {
    buf: &'a [u8],
    pos: usize,
}

impl<'a> Reader<'a> {
    pub fn new(buf: &'a [u8]) -> Self {
        Self { buf, pos: 0 }
    }

    pub fn u8(&mut self) -> Result<u8, String> {
        if self.pos >= self.buf.len() {
            return Err("truncated u8".into());
        }
        let v = self.buf[self.pos];
        self.pos += 1;
        Ok(v)
    }

    pub fn bool(&mut self) -> Result<bool, String> {
        match self.u8()? {
            0 => Ok(false),
            1 => Ok(true),
            x => Err(format!("invalid bool tag {x}")),
        }
    }

    pub fn u32(&mut self) -> Result<u32, String> {
        if self.pos + 4 > self.buf.len() {
            return Err("truncated u32".into());
        }
        let v = u32::from_be_bytes(self.buf[self.pos..self.pos + 4].try_into().unwrap());
        self.pos += 4;
        Ok(v)
    }

    pub fn u64(&mut self) -> Result<u64, String> {
        if self.pos + 8 > self.buf.len() {
            return Err("truncated u64".into());
        }
        let v = u64::from_be_bytes(self.buf[self.pos..self.pos + 8].try_into().unwrap());
        self.pos += 8;
        Ok(v)
    }

    pub fn bytes(&mut self) -> Result<Vec<u8>, String> {
        let len = self.u32()? as usize;
        if self.pos + len > self.buf.len() {
            return Err("truncated bytes".into());
        }
        let out = self.buf[self.pos..self.pos + len].to_vec();
        self.pos += len;
        Ok(out)
    }

    pub fn opt_u64(&mut self) -> Result<Option<u64>, String> {
        if self.bool()? {
            Ok(Some(self.u64()?))
        } else {
            Ok(None)
        }
    }

    pub fn list<T, F: FnMut(&mut Self) -> Result<T, String>>(
        &mut self,
        mut f: F,
    ) -> Result<Vec<T>, String> {
        let n = self.u32()? as usize;
        let mut out = Vec::with_capacity(n.min(1024));
        for _ in 0..n {
            out.push(f(self)?);
        }
        Ok(out)
    }
}

pub struct Writer {
    pub buf: Vec<u8>,
}

impl Writer {
    pub fn new() -> Self {
        Self { buf: Vec::new() }
    }

    pub fn u8(&mut self, v: u8) {
        self.buf.push(v);
    }

    pub fn bool(&mut self, v: bool) {
        self.buf.push(if v { 1 } else { 0 });
    }

    pub fn u32(&mut self, v: u32) {
        self.buf.extend_from_slice(&v.to_be_bytes());
    }

    pub fn u64(&mut self, v: u64) {
        self.buf.extend_from_slice(&v.to_be_bytes());
    }

    pub fn bytes(&mut self, b: &[u8]) {
        self.u32(b.len() as u32);
        self.buf.extend_from_slice(b);
    }

    pub fn opt_u64(&mut self, v: Option<u64>) {
        match v {
            None => self.bool(false),
            Some(x) => {
                self.bool(true);
                self.u64(x);
            }
        }
    }
}

pub fn encode_role(w: &mut Writer, r: StateRole) {
    let tag = match r {
        StateRole::Follower => 0,
        StateRole::PreCandidate => 1,
        StateRole::Candidate => 2,
        StateRole::Leader => 3,
    };
    w.u8(tag);
}

pub fn decode_conf_state(r: &mut Reader) -> Result<ConfState, String> {
    Ok(ConfState {
        voters: r.list(|r| r.u64())?,
        learners: r.list(|r| r.u64())?,
        voters_outgoing: r.list(|r| r.u64())?,
        learners_next: r.list(|r| r.u64())?,
        auto_leave: r.bool()?,
    })
}

pub fn encode_conf_state(w: &mut Writer, cs: &ConfState) {
    for slice in [
        cs.voters.as_slice(),
        cs.learners.as_slice(),
        cs.voters_outgoing.as_slice(),
        cs.learners_next.as_slice(),
    ] {
        w.u32(slice.len() as u32);
        for &id in slice {
            w.u64(id);
        }
    }
    w.bool(cs.auto_leave);
}

pub fn decode_conf_change(r: &mut Reader) -> Result<ConfChangeV2, String> {
    let changes = r.list(|r| {
        let tag = r.u8()?;
        let node_id = r.u64()?;
        let change_type = match tag {
            0 => ConfChangeType::AddNode as i32,
            1 => ConfChangeType::AddLearnerNode as i32,
            2 => ConfChangeType::RemoveNode as i32,
            _ => return Err(format!("invalid conf_change_kind {tag}")),
        };
        Ok(ConfChangeSingle {
            change_type,
            node_id,
        })
    })?;
    let transition = match r.u8()? {
        0 => ConfChangeTransition::Auto as i32,
        1 => ConfChangeTransition::Explicit as i32,
        2 => ConfChangeTransition::Implicit as i32,
        x => return Err(format!("invalid conf_change_transition {x}")),
    };
    let context = r.bytes()?;
    Ok(ConfChangeV2 {
        transition,
        changes,
        context,
    })
}

pub fn encode_conf_change(w: &mut Writer, cc: &ConfChangeV2) {
    w.u32(cc.changes.len() as u32);
    for c in &cc.changes {
        let tag = match c.get_change_type() {
            ConfChangeType::AddNode => 0,
            ConfChangeType::AddLearnerNode => 1,
            ConfChangeType::RemoveNode => 2,
        };
        w.u8(tag);
        w.u64(c.node_id);
    }
    let tr = match cc.get_transition() {
        ConfChangeTransition::Auto => 0,
        ConfChangeTransition::Explicit => 1,
        ConfChangeTransition::Implicit => 2,
    };
    w.u8(tr);
    w.bytes(&cc.context);
}

pub fn decode_hard_state(r: &mut Reader) -> Result<HardState, String> {
    Ok(HardState {
        term: r.u64()?,
        vote: r.opt_u64()?.unwrap_or(0),
        commit: r.u64()?,
    })
}

pub fn encode_hard_state(w: &mut Writer, hs: &HardState) {
    w.u64(hs.term);
    w.opt_u64(if hs.vote == 0 { None } else { Some(hs.vote) });
    w.u64(hs.commit);
}

pub fn decode_entry(r: &mut Reader) -> Result<Entry, String> {
    let term = r.u64()?;
    let index = r.u64()?;
    let mut e = Entry {
        term,
        index,
        ..Default::default()
    };
    match r.u8()? {
        0 => {
            e.entry_type = EntryType::EntryNormal as i32;
            e.data = r.bytes()?;
        }
        1 => {
            e.entry_type = EntryType::EntryConfChangeV2 as i32;
            let cc = decode_conf_change(r)?;
            e.data = cc.encode_to_vec();
        }
        x => return Err(format!("invalid entry_kind {x}")),
    }
    Ok(e)
}

pub fn encode_entry(w: &mut Writer, e: &Entry) -> Result<(), String> {
    w.u64(e.term);
    w.u64(e.index);
    match e.get_entry_type() {
        EntryType::EntryNormal => {
            w.u8(0);
            w.bytes(&e.data);
        }
        EntryType::EntryConfChangeV2 => {
            w.u8(1);
            let cc = ConfChangeV2::decode(e.data.as_slice())
                .map_err(|err| format!("conf change v2 decode: {err}"))?;
            encode_conf_change(w, &cc);
        }
        EntryType::EntryConfChange => {
            let legacy = ConfChange::decode(e.data.as_slice())
                .map_err(|err| format!("conf change v1 decode: {err}"))?;
            let cc = ConfChangeV2 {
                transition: ConfChangeTransition::Auto as i32,
                changes: vec![ConfChangeSingle {
                    change_type: legacy.change_type,
                    node_id: legacy.node_id,
                }],
                context: legacy.context,
            };
            w.u8(1);
            encode_conf_change(w, &cc);
        }
    }
    Ok(())
}

pub fn decode_snapshot_meta(r: &mut Reader) -> Result<Snapshot, String> {
    let index = r.u64()?;
    let term = r.u64()?;
    let cs = decode_conf_state(r)?;
    let lineage = r.bytes()?;
    let committed_lsn = r.u64()?;
    let manifest_digest = r.bytes()?;
    let mut dw = Writer::new();
    dw.bytes(&lineage);
    dw.u64(committed_lsn);
    dw.bytes(&manifest_digest);
    Ok(Snapshot {
        data: dw.buf,
        metadata: Some(SnapshotMetadata {
            conf_state: Some(cs),
            index,
            term,
        }),
    })
}

pub fn encode_snapshot_meta(w: &mut Writer, snap: &Snapshot) -> Result<(), String> {
    let meta = snap.get_metadata();
    w.u64(meta.index);
    w.u64(meta.term);
    encode_conf_state(w, meta.get_conf_state());
    if snap.data.is_empty() {
        w.bytes(&[]);
        w.u64(0);
        w.bytes(&[]);
    } else {
        let mut dr = Reader::new(&snap.data);
        let lineage = dr.bytes()?;
        let committed_lsn = dr.u64()?;
        let manifest_digest = dr.bytes()?;
        w.bytes(&lineage);
        w.u64(committed_lsn);
        w.bytes(&manifest_digest);
    }
    Ok(())
}

pub fn decode_message(r: &mut Reader) -> Result<Message, String> {
    let mut m = Message {
        from: r.u64()?,
        to: r.u64()?,
        term: r.u64()?,
        ..Default::default()
    };
    match r.u8()? {
        0 => {
            m.msg_type = MessageType::MsgRequestPreVote as i32;
            m.log_term = r.u64()?;
            m.index = r.u64()?;
        }
        1 => {
            m.msg_type = MessageType::MsgRequestPreVoteResponse as i32;
            m.reject = r.bool()?;
        }
        2 => {
            m.msg_type = MessageType::MsgRequestVote as i32;
            m.log_term = r.u64()?;
            m.index = r.u64()?;
            if r.bool()? {
                m.context = b"CampaignTransfer".to_vec();
            }
        }
        3 => {
            m.msg_type = MessageType::MsgRequestVoteResponse as i32;
            m.reject = r.bool()?;
        }
        4 => {
            m.msg_type = MessageType::MsgAppend as i32;
            m.log_term = r.u64()?;
            m.index = r.u64()?;
            m.entries = r.list(decode_entry)?;
            m.commit = r.u64()?;
        }
        5 => {
            m.msg_type = MessageType::MsgAppendResponse as i32;
            m.index = r.u64()?;
            m.reject = r.bool()?;
            m.reject_hint = r.u64()?;
            m.log_term = r.u64()?;
        }
        6 => {
            m.msg_type = MessageType::MsgHeartbeat as i32;
            m.context = r.bytes()?;
        }
        7 => {
            m.msg_type = MessageType::MsgHeartbeatResponse as i32;
            m.context = r.bytes()?;
        }
        8 => {
            m.msg_type = MessageType::MsgReadIndex as i32;
            m.entries = vec![Entry {
                data: r.bytes()?,
                ..Default::default()
            }];
        }
        9 => {
            m.msg_type = MessageType::MsgReadIndexResp as i32;
            m.index = r.u64()?;
            m.entries = vec![Entry {
                data: r.bytes()?,
                ..Default::default()
            }];
        }
        10 => {
            m.msg_type = MessageType::MsgSnapshot as i32;
            m.snapshot = Some(decode_snapshot_meta(r)?);
        }
        11 => {
            m.msg_type = MessageType::MsgTimeoutNow as i32;
        }
        x => return Err(format!("invalid message_kind {x}")),
    }
    Ok(m)
}

pub fn encode_message(w: &mut Writer, m: &Message) -> Result<(), String> {
    w.u64(m.from);
    w.u64(m.to);
    w.u64(m.term);
    match m.get_msg_type() {
        MessageType::MsgRequestPreVote => {
            w.u8(0);
            w.u64(m.log_term);
            w.u64(m.index);
        }
        MessageType::MsgRequestPreVoteResponse => {
            w.u8(1);
            w.bool(m.reject);
        }
        MessageType::MsgRequestVote => {
            w.u8(2);
            w.u64(m.log_term);
            w.u64(m.index);
            w.bool(m.context.as_slice() == b"CampaignTransfer");
        }
        MessageType::MsgRequestVoteResponse => {
            w.u8(3);
            w.bool(m.reject);
        }
        MessageType::MsgAppend => {
            w.u8(4);
            w.u64(m.log_term);
            w.u64(m.index);
            w.u32(m.entries.len() as u32);
            for e in &m.entries {
                encode_entry(w, e)?;
            }
            w.u64(m.commit);
        }
        MessageType::MsgAppendResponse => {
            w.u8(5);
            w.u64(m.index);
            w.bool(m.reject);
            w.u64(m.reject_hint);
            w.u64(m.log_term);
        }
        MessageType::MsgHeartbeat => {
            w.u8(6);
            w.bytes(&m.context);
        }
        MessageType::MsgHeartbeatResponse => {
            w.u8(7);
            w.bytes(&m.context);
        }
        MessageType::MsgReadIndex => {
            w.u8(8);
            let ctx = m.entries.first().map(|e| e.data.as_slice()).unwrap_or(&[]);
            w.bytes(ctx);
        }
        MessageType::MsgReadIndexResp => {
            w.u8(9);
            w.u64(m.index);
            let ctx = m.entries.first().map(|e| e.data.as_slice()).unwrap_or(&[]);
            w.bytes(ctx);
        }
        MessageType::MsgSnapshot => {
            w.u8(10);
            encode_snapshot_meta(w, m.get_snapshot())?;
        }
        MessageType::MsgTimeoutNow => {
            w.u8(11);
        }
        other => return Err(format!("unsupported outbound raft message {other:?}")),
    }
    Ok(())
}

pub fn decode_config(r: &mut Reader) -> Result<Config, String> {
    let mut c = Config::default();
    c.id = r.u64()?;
    c.election_tick = r.u32()? as usize;
    c.heartbeat_tick = r.u32()? as usize;
    c.applied = r.u64()?;
    c.max_size_per_msg = r.u32()? as u64;
    c.max_inflight_msgs = r.u32()? as usize;
    c.pre_vote = r.bool()?;
    c.check_quorum = r.bool()?;
    c.read_only_option = match r.u8()? {
        0 => ReadOnlyOption::Safe,
        1 => ReadOnlyOption::LeaseBased,
        x => return Err(format!("invalid read_only_option {x}")),
    };
    Ok(c)
}

pub fn encode_soft_state(w: &mut Writer, ss: &SoftState) {
    w.opt_u64(if ss.leader_id == 0 { None } else { Some(ss.leader_id) });
    encode_role(w, ss.raft_state);
}

pub fn encode_read_state(w: &mut Writer, rs: &ReadState) {
    w.u64(rs.index);
    w.bytes(&rs.request_ctx);
}
