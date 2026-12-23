//! Loops as flat code. After some iterations of a loop the types of its variables are
//! known: statements and conditions of single numbers become instructions for them, run
//! without walking the tree. The variables stay in their slots, and each instruction
//! checks what it finds there: whatever is not as expected (another type, an `NA`, a
//! position outside) sends its whole statement, which has changed nothing yet, back to
//! the tree.

use super::*;

/// A register if below [`REGS`], else a variable: how many frames out, and its slot.
type Src = u16;
const REGS: u16 = 64;
/// the registers below are for results, the others hold constants
const TEMPS: u16 = 32;

#[derive(Clone, Copy, PartialEq)]
enum Ty {
    D,
    I,
    L,
}

/// First what is written, then what is read; jumps end in where to and on what.
#[derive(Clone, Copy)]
enum Ins {
    SetD(Src, Src),
    SetI(Src, Src),
    SetL(Src, Src),
    MovD(Src, Src),
    MovI(Src, Src),
    MovL(Src, Src),
    ToD(Src, Src),
    /// a double as a position
    ToAt(Src, Src),
    Trunc(Src, Src),
    AddD(Src, Src, Src),
    SubD(Src, Src, Src),
    MulD(Src, Src, Src),
    DivD(Src, Src, Src),
    MinD(Src, Src, Src),
    MaxD(Src, Src, Src),
    NegD(Src, Src),
    Fun(F, Src, Src),
    AddI(Src, Src, Src),
    SubI(Src, Src, Src),
    MulI(Src, Src, Src),
    Len(Src, Src),
    /// the position in a matrix of a row and a column
    At2(Src, Src, Src, Src),
    GetD(Src, Src, Src),
    GetI(Src, Src, Src),
    GetL(Src, Src, Src),
    /// vector, position, value
    PutD(Src, Src, Src),
    PutI(Src, Src, Src),
    PutL(Src, Src, Src),
    LtD(Src, Src, u16, bool),
    LeD(Src, Src, u16, bool),
    EqD(Src, Src, u16, bool),
    LtI(Src, Src, u16, bool),
    LeI(Src, Src, u16, bool),
    EqI(Src, Src, u16, bool),
    True(Src, u16, bool),
    Jump(u16),
    /// a statement, a condition only the tree can do: its unit
    Exec(u16),
    Test(u16),
    /// start a `for`: over which of [`Tape::over`]
    For(u16),
    /// its variable's next value, or on to the end
    Next(Src, u16),
    End,
    Turn,
    Stop,
}

/// The instructions of one statement or condition, and what the tree does instead.
struct Unit<'p> {
    from: u16,
    end: u16,
    nd: &'p Nd,
    /// a condition: where to go on what
    jump: Option<(u16, bool)>,
}

pub(super) struct Tape<'p> {
    ins: Vec<Ins>,
    units: Vec<Unit<'p>>,
    over: Vec<&'p Nd>,
    d: [f64; REGS as usize],
    i: [i32; REGS as usize],
    /// where a `for` goes on: its [`Ins::Next`]
    next: u16,
}

struct Maker<'a, 'p, 'r> {
    run: &'a Run<'p, 'r>,
    f: u32,
    t: Tape<'p>,
    /// the place of each label; until the end jumps hold labels
    labels: Vec<u16>,
    /// registers and constants in use
    temps: u16,
    consts: [u16; 2],
    /// where `next` and `break` go
    around: Vec<(u16, u16)>,
    flat: u32,
}

impl<'p> Maker<'_, 'p, '_> {
    fn here(&self) -> u16 {
        self.t.ins.len() as u16
    }
    fn emit(&mut self, i: Ins) {
        self.t.ins.push(i);
    }
    fn label(&mut self) -> u16 {
        self.labels.push(0);
        self.labels.len() as u16 - 1
    }
    fn place(&mut self, label: u16) {
        self.labels[label as usize] = self.here();
    }
    fn temp(&mut self) -> Option<Src> {
        self.temps += 1;
        (self.temps <= TEMPS).then(|| self.temps - 1)
    }
    fn const_d(&mut self, x: f64) -> Option<Src> {
        let used = TEMPS..TEMPS + self.consts[0];
        let same = |&k: &u16| self.t.d[k as usize].to_bits() == x.to_bits();
        if let Some(k) = used.clone().find(same) {
            return Some(k);
        }
        let k = used.end;
        self.consts[0] += 1;
        *self.t.d.get_mut(k as usize)? = x;
        Some(k)
    }
    fn const_i(&mut self, x: i32) -> Option<Src> {
        let used = TEMPS..TEMPS + self.consts[1];
        if let Some(k) = used.clone().find(|&k| self.t.i[k as usize] == x) {
            return Some(k);
        }
        let k = used.end;
        self.consts[1] += 1;
        *self.t.i.get_mut(k as usize)? = x;
        Some(k)
    }
    fn var(&self, at: At) -> Option<Src> {
        (at.0 < 4 && at.1 < 8192).then(|| REGS + (at.1 << 2 | at.0) as u16)
    }
    fn value(&self, at: At) -> Option<&V> {
        self.run.read(at, self.f)
    }

    fn as_d(&mut self, (ty, x): (Ty, Src)) -> Option<Src> {
        if ty == Ty::D {
            return Some(x);
        }
        if (TEMPS..REGS).contains(&x) {
            return self.const_d(i2d(self.t.i[x as usize]));
        }
        let to = self.temp()?;
        self.emit(Ins::ToD(to, x));
        Some(to)
    }
    /// the vector and the position of `x[i]`, `x[i, j]`
    fn element(&mut self, at: At, idx: &'p [Option<Nd>]) -> Option<(Src, Src)> {
        let x = self.var(at)?;
        let mut place = |i: &'p Option<Nd>| {
            Some(match self.number(i.as_ref()?)? {
                (Ty::D, i) => {
                    let to = self.temp()?;
                    self.emit(Ins::ToAt(to, i));
                    to
                }
                (Ty::I, i) => i,
                _ => return None,
            })
        };
        match idx {
            [i] => Some((x, place(i)?)),
            [i, j] => {
                let (i, j) = (place(i)?, place(j)?);
                let to = self.temp()?;
                self.emit(Ins::At2(to, x, i, j));
                Some((x, to))
            }
            _ => None,
        }
    }

    /// The instructions for a number, and where it is then; `None`: not possible.
    fn number(&mut self, nd: &'p Nd) -> Option<(Ty, Src)> {
        let ty = |v: &V| match v {
            V::D(_) => Some(Ty::D),
            V::I(_) => Some(Ty::I),
            V::L(_) => Some(Ty::L),
            _ => None,
        };
        Some(match nd {
            Nd::K(v) => match v.sc()? {
                Sc::D(x) => (Ty::D, self.const_d(x)?),
                Sc::I(x) => (Ty::I, self.const_i(x)?),
                Sc::L(x) => (Ty::L, self.const_i(x)?),
            },
            Nd::Var(at) => (ty(self.value(*at)?)?, self.var(*at)?),
            Nd::Block(b) => match &b[..] {
                [x] => self.number(x)?,
                _ => return None,
            },
            Nd::Bin(op @ (Op::Add | Op::Sub | Op::Mul | Op::Div), a, b, _) => {
                let (a, b) = (self.number(a)?, self.number(b)?);
                if *op != Op::Div && a.0 != Ty::D && b.0 != Ty::D {
                    let to = self.temp()?;
                    self.emit(match op {
                        Op::Add => Ins::AddI(to, a.1, b.1),
                        Op::Sub => Ins::SubI(to, a.1, b.1),
                        _ => Ins::MulI(to, a.1, b.1),
                    });
                    return Some((Ty::I, to));
                }
                let (a, b) = (self.as_d(a)?, self.as_d(b)?);
                let to = self.temp()?;
                self.emit(match op {
                    Op::Add => Ins::AddD(to, a, b),
                    Op::Sub => Ins::SubD(to, a, b),
                    Op::Mul => Ins::MulD(to, a, b),
                    _ => Ins::DivD(to, a, b),
                });
                (Ty::D, to)
            }
            Nd::Bin(Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge, ..)
            | Nd::Short(..)
            | Nd::Bi(F::Not, _) => {
                let to = self.temp()?;
                let (no, end) = (self.label(), self.label());
                let (one, zero) = (self.const_i(1)?, self.const_i(0)?);
                self.condition(nd, no, false)?;
                self.emit(Ins::MovL(to, one));
                self.emit(Ins::Jump(end));
                self.place(no);
                self.emit(Ins::MovL(to, zero));
                self.place(end);
                (Ty::L, to)
            }
            Nd::If(c, a, Some(b)) => {
                let to = self.temp()?;
                let (no, end) = (self.label(), self.label());
                self.condition(c, no, false)?;
                let (ty, a) = self.number(a)?;
                let mov = match ty {
                    Ty::D => Ins::MovD,
                    Ty::I => Ins::MovI,
                    Ty::L => Ins::MovL,
                };
                self.emit(mov(to, a));
                self.emit(Ins::Jump(end));
                self.place(no);
                let b = self.number(b)?;
                if b.0 != ty {
                    return None;
                }
                self.emit(mov(to, b.1));
                self.place(end);
                (ty, to)
            }
            Nd::At(x, idx, true, _) => {
                let Nd::Var(at) = &**x else {
                    return None;
                };
                let v = self.value(*at)?;
                let ty = match v {
                    V::Dv(_) => Ty::D,
                    V::Iv(_) => Ty::I,
                    V::Lv(_) => Ty::L,
                    _ => return None,
                };
                if v.named() {
                    return None;
                }
                let (x, i) = self.element(*at, idx)?;
                let to = self.temp()?;
                self.emit(match ty {
                    Ty::D => Ins::GetD(to, x, i),
                    Ty::I => Ins::GetI(to, x, i),
                    Ty::L => Ins::GetL(to, x, i),
                });
                (ty, to)
            }
            Nd::Neg(x) => match self.number(x)? {
                (Ty::D, x) => {
                    let to = self.temp()?;
                    self.emit(Ins::NegD(to, x));
                    (Ty::D, to)
                }
                (_, x) => {
                    let to = self.temp()?;
                    let zero = self.const_i(0)?;
                    self.emit(Ins::SubI(to, zero, x));
                    (Ty::I, to)
                }
            },
            Nd::Bi(F::Length, x) => {
                let Some(Nd::Var(at)) = x.first()? else {
                    return None;
                };
                if !matches!(self.value(*at)?, V::Dv(_) | V::Iv(_) | V::Lv(_)) {
                    return None;
                }
                let (to, x) = (self.temp()?, self.var(*at)?);
                self.emit(Ins::Len(to, x));
                (Ty::I, to)
            }
            Nd::Bi(F::AsInteger, x) => match self.number(x.first()?.as_ref()?)? {
                (Ty::D, x) => {
                    let to = self.temp()?;
                    self.emit(Ins::Trunc(to, x));
                    (Ty::I, to)
                }
                (Ty::I, x) => (Ty::I, x),
                (_, x) => {
                    let (to, zero) = (self.temp()?, self.const_i(0)?);
                    self.emit(Ins::AddI(to, x, zero));
                    (Ty::I, to)
                }
            },
            Nd::Bi(g @ (F::Min | F::Max), x) => {
                let mut best = None;
                for x in x {
                    let (Ty::D, x) = self.number(x.as_ref()?)? else {
                        return None;
                    };
                    let Some(b) = best else {
                        best = Some(x);
                        continue;
                    };
                    let to = self.temp()?;
                    self.emit(if *g == F::Min {
                        Ins::MinD(to, b, x)
                    } else {
                        Ins::MaxD(to, b, x)
                    });
                    best = Some(to);
                }
                // (of one alone an `NA` would not be seen)
                (Ty::D, best.filter(|_| x.len() > 1)?)
            }
            Nd::Bi(g @ (F::Abs | F::Sqrt | F::Exp | F::Log | F::Floor | F::Ceiling), x) => {
                let (Ty::D, x) = self.number(x.first()?.as_ref()?)? else {
                    return None;
                };
                let to = self.temp()?;
                self.emit(Ins::Fun(*g, to, x));
                (Ty::D, to)
            }
            _ => return None,
        })
    }

    /// Jump to `label` if the condition is `on`, else go on.
    fn condition(&mut self, nd: &'p Nd, label: u16, on: bool) -> Option<()> {
        match nd {
            Nd::Bin(op @ (Op::Eq | Op::Ne | Op::Lt | Op::Le | Op::Gt | Op::Ge), a, b, _) => {
                let (a, b) = (self.number(a)?, self.number(b)?);
                let dbl = a.0 == Ty::D || b.0 == Ty::D;
                let (a, b) = if dbl {
                    (self.as_d(a)?, self.as_d(b)?)
                } else {
                    (a.1, b.1)
                };
                self.emit(match (op, dbl) {
                    (Op::Lt, true) => Ins::LtD(a, b, label, on),
                    (Op::Le, true) => Ins::LeD(a, b, label, on),
                    (Op::Gt, true) => Ins::LtD(b, a, label, on),
                    (Op::Ge, true) => Ins::LeD(b, a, label, on),
                    (Op::Eq, true) => Ins::EqD(a, b, label, on),
                    (_, true) => Ins::EqD(a, b, label, !on),
                    (Op::Lt, _) => Ins::LtI(a, b, label, on),
                    (Op::Le, _) => Ins::LeI(a, b, label, on),
                    (Op::Gt, _) => Ins::LtI(b, a, label, on),
                    (Op::Ge, _) => Ins::LeI(b, a, label, on),
                    (Op::Eq, _) => Ins::EqI(a, b, label, on),
                    _ => Ins::EqI(a, b, label, !on),
                });
            }
            Nd::Bi(F::Not, x) => self.condition(x.first()?.as_ref()?, label, !on)?,
            Nd::Short(is_and, a, b) => {
                // (`a` alone settles it if it is the other way than `is_and`)
                if on != *is_and {
                    self.condition(a, label, on)?;
                    self.condition(b, label, on)?;
                } else {
                    let past = self.label();
                    self.condition(a, past, !on)?;
                    self.condition(b, label, on)?;
                    self.place(past);
                }
            }
            nd => match self.number(nd)? {
                (Ty::D, x) => {
                    let zero = self.const_d(0.0)?;
                    self.emit(Ins::EqD(x, zero, label, !on));
                }
                (_, x) => self.emit(Ins::True(x, label, on)),
            },
        }
        Some(())
    }

    /// A unit made by `make`, or the tree in its place.
    fn unit(
        &mut self,
        nd: &'p Nd,
        jump: Option<(u16, bool)>,
        make: impl FnOnce(&mut Self) -> Option<()>,
    ) {
        let (from, consts) = (self.here(), self.consts);
        self.temps = 0;
        if make(self).is_some() {
            self.flat += 1;
        } else {
            self.t.ins.truncate(from as usize);
            self.consts = consts;
            let id = self.t.units.len() as u16;
            self.emit(if jump.is_some() {
                Ins::Test(id)
            } else {
                Ins::Exec(id)
            });
        }
        let end = self.here();
        self.t.units.push(Unit {
            from,
            end,
            nd,
            jump,
        });
    }

    fn statement(&mut self, nd: &'p Nd) {
        match nd {
            Nd::Block(b) => b.iter().for_each(|s| self.statement(s)),
            Nd::If(c, t, e) => {
                let no = self.label();
                self.unit(c, Some((no, false)), |m| m.condition(c, no, false));
                self.statement(t);
                if let Some(e) = e {
                    let end = self.label();
                    self.emit(Ins::Jump(end));
                    self.place(no);
                    self.statement(e);
                    self.place(end);
                } else {
                    self.place(no);
                }
            }
            Nd::Jump(stop) => {
                let (next, end) = self.around[self.around.len() - 1];
                self.emit(Ins::Jump(if *stop { end } else { next }));
            }
            Nd::For(slot, seq, body) => {
                self.t.over.push(seq);
                self.emit(Ins::For(self.t.over.len() as u16 - 1));
                self.round(Some(*slot), None, body);
            }
            Nd::While(c, body) => self.round(None, Some(c), body),
            Nd::Set(at, rhs) => self.unit(nd, None, |m| {
                let (ty, x) = m.number(rhs)?;
                let to = m.var(*at)?;
                m.emit(match ty {
                    Ty::D => Ins::SetD(to, x),
                    Ty::I => Ins::SetI(to, x),
                    Ty::L => Ins::SetL(to, x),
                });
                Some(())
            }),
            Nd::SetAt(at, way, rhs) => self.unit(nd, None, |m| {
                let [Step::Idx(idx, _)] = &way[..] else {
                    return None;
                };
                let v = m.number(rhs)?;
                let kind = match (m.value(*at)?, v.0) {
                    (V::Dv(_), _) => Ty::D,
                    (V::Iv(_), Ty::I | Ty::L) => Ty::I,
                    (V::Lv(_), Ty::L) => Ty::L,
                    _ => return None,
                };
                let v = if kind == Ty::D { m.as_d(v)? } else { v.1 };
                let (x, i) = m.element(*at, idx)?;
                m.emit(match kind {
                    Ty::D => Ins::PutD(x, i, v),
                    Ty::I => Ins::PutI(x, i, v),
                    Ty::L => Ins::PutL(x, i, v),
                });
                Some(())
            }),
            _ => self.unit(nd, None, |_| None),
        }
    }

    /// The rounds of a loop: over a sequence started before, or while `c` holds.
    fn round(&mut self, slot: Option<u32>, c: Option<&'p Nd>, body: &'p Nd) {
        let (next, end) = (self.label(), self.label());
        self.place(next);
        if let Some(slot) = slot {
            let to = self.var((0, slot)).unwrap_or(u16::MAX);
            self.emit(Ins::Next(to, end));
        }
        if let Some(c) = c {
            self.unit(c, Some((end, false)), |m| m.condition(c, end, false));
        }
        self.emit(Ins::Turn);
        self.around.push((next, end));
        self.statement(body);
        self.around.pop();
        self.emit(Ins::Jump(next));
        self.place(end);
        if slot.is_some() {
            self.emit(Ins::End);
        }
    }

    fn finish(mut self) -> Option<Tape<'p>> {
        self.emit(Ins::Stop);
        // (each statement of numbers counts; without any the tree does as well)
        let far = |i: &Ins| matches!(i, Ins::Next(u16::MAX, _));
        let long = self.t.ins.len().max(self.labels.len()) > 60_000;
        if self.flat == 0 || long || self.t.ins.iter().any(far) {
            return None;
        }
        for i in &mut self.t.ins {
            use Ins::*;
            if let LtD(.., to, _)
            | LeD(.., to, _)
            | EqD(.., to, _)
            | LtI(.., to, _)
            | LeI(.., to, _)
            | EqI(.., to, _)
            | True(_, to, _)
            | Jump(to)
            | Next(_, to) = i
            {
                *to = self.labels[*to as usize];
            }
        }
        for u in &mut self.t.units {
            if let Some((to, _)) = &mut u.jump {
                *to = self.labels[*to as usize];
            }
        }
        Some(self.t)
    }
}

/// The loop `nd` as flat code, by the values its variables have now.
pub(super) fn make<'p>(run: &Run<'p, '_>, nd: &'p Nd, f: u32) -> Option<Tape<'p>> {
    let mut m = Maker {
        run,
        f,
        t: Tape {
            ins: vec![],
            units: vec![],
            over: vec![],
            d: [0.0; REGS as usize],
            i: [0; REGS as usize],
            next: 0,
        },
        labels: vec![],
        temps: 0,
        consts: [0, 0],
        around: vec![],
        flat: 0,
    };
    m.statement(nd);
    if let Nd::For(..) = nd {
        m.t.next = 1; // (after its `Ins::For`)
    }
    m.finish()
}

impl<'p> Run<'p, '_> {
    /// Go on with a loop: a `for` over `seq` from element `at`, or a `while`.
    pub(super) fn play(&mut self, t: &Tape<'p>, seq: Option<(V, usize)>, f: u32) -> R<()> {
        let (mut d, mut i) = (t.d, t.i);
        let mut over: Vec<(V, usize)> = Vec::from_iter(seq);
        let mut pc = t.next as usize;
        let mut base = [f; 4];
        for k in 1..4 {
            base[k] = match self.stack[base[k - 1] as usize - 1] {
                Slot::Up(g) => g,
                _ => return Err(Bail),
            };
        }
        // the slot of a variable
        let slot = |x: Src| (base[(x & 3) as usize] + u32::from((x - REGS) >> 2)) as usize;
        const R: usize = REGS as usize - 1;
        loop {
            macro_rules! back {
                () => {{
                    // the statement by the tree
                    let u = &t.units[t.units.partition_point(|u| (u.from as usize) <= pc) - 1];
                    pc = self.instead(u, f)?;
                    continue;
                }};
            }
            macro_rules! d {
                ($x:expr) => {
                    if $x < REGS {
                        d[$x as usize & R]
                    } else if let Slot::Val(V::D(x)) = &self.stack[slot($x)] {
                        *x
                    } else {
                        back!()
                    }
                };
            }
            // (a whole number or a flag)
            macro_rules! i {
                ($x:expr) => {
                    if $x < REGS {
                        i[$x as usize & R]
                    } else if let Slot::Val(V::I(x) | V::L(x)) = &self.stack[slot($x)] {
                        *x
                    } else {
                        back!()
                    }
                };
            }
            // (one of just this type)
            macro_rules! just {
                ($kind:ident, $x:expr) => {
                    if $x < REGS {
                        i[$x as usize & R]
                    } else if let Slot::Val(V::$kind(x)) = &self.stack[slot($x)] {
                        *x
                    } else {
                        back!()
                    }
                };
            }
            macro_rules! set {
                ($kind:ident, $to:expr, $v:expr) => {{
                    let v = $v;
                    match &mut self.stack[slot($to)] {
                        Slot::Val(V::$kind(o)) => *o = v,
                        o => *o = Slot::Val(V::$kind(v)),
                    }
                }};
            }
            macro_rules! get {
                ($kind:ident, $x:expr, $at:expr) => {{
                    let k = just!(I, $at);
                    match &self.stack[slot($x)] {
                        Slot::Val(V::$kind(a)) if matches!(a.tag, Tag::None | Tag::Attr) => {
                            match a.v.get((k as usize).wrapping_sub(1)) {
                                Some(&x) => x,
                                None => back!(),
                            }
                        }
                        _ => back!(),
                    }
                }};
            }
            macro_rules! put {
                ($kind:ident, $x:expr, $at:expr, $v:expr) => {{
                    let (k, v) = (just!(I, $at), $v);
                    let Slot::Val(V::$kind(a)) = &mut self.stack[slot($x)] else {
                        back!()
                    };
                    let Some(a) = Rc::get_mut(a) else { back!() };
                    match a.v.get_mut((k as usize).wrapping_sub(1)) {
                        Some(x) => *x = v,
                        None => back!(),
                    }
                }};
            }
            macro_rules! test {
                ($a:expr, $b:expr, $na:expr, $op:tt, $to:expr, $on:expr) => {{
                    let (a, b) = ($a, $b);
                    if $na(a) || $na(b) {
                        back!();
                    }
                    if (a $op b) == $on {
                        pc = $to as usize;
                        continue;
                    }
                }};
            }
            macro_rules! whole {
                ($to:expr, $a:expr, $b:expr, $f:ident) => {{
                    let (a, b) = (i!($a), i!($b));
                    match a.$f(b) {
                        Some(x) if x != NA_INT && a != NA_INT && b != NA_INT => {
                            i[$to as usize & R] = x
                        }
                        _ => back!(),
                    }
                }};
            }
            let na = |x: i32| x == NA_INT;
            match t.ins[pc] {
                Ins::SetD(to, x) => set!(D, to, d!(x)),
                Ins::SetI(to, x) => set!(I, to, just!(I, x)),
                Ins::SetL(to, x) => set!(L, to, just!(L, x)),
                Ins::MovD(to, x) => d[to as usize & R] = d!(x),
                Ins::MovI(to, x) => i[to as usize & R] = just!(I, x),
                Ins::MovL(to, x) => i[to as usize & R] = just!(L, x),
                Ins::ToD(to, x) => d[to as usize & R] = i2d(i!(x)),
                Ins::ToAt(to, x) => {
                    let x = d!(x);
                    if !(1.0..2_147_483_648.0).contains(&x) {
                        back!();
                    }
                    i[to as usize & R] = x as i32;
                }
                Ins::Trunc(to, x) => {
                    let x = d!(x);
                    #[allow(clippy::neg_cmp_op_on_partial_ord)] // (true for a `NaN` too)
                    if !(x.abs() < 2_147_483_648.0) {
                        back!();
                    }
                    i[to as usize & R] = x as i32;
                }
                Ins::AddD(to, a, b) => d[to as usize & R] = d!(a) + d!(b),
                Ins::SubD(to, a, b) => d[to as usize & R] = d!(a) - d!(b),
                Ins::MulD(to, a, b) => d[to as usize & R] = d!(a) * d!(b),
                Ins::DivD(to, a, b) => d[to as usize & R] = d!(a) / d!(b),
                Ins::MinD(to, a, b) => {
                    let (a, b) = (d!(a), d!(b));
                    if a.is_nan() || b.is_nan() {
                        back!();
                    }
                    d[to as usize & R] = if b < a { b } else { a };
                }
                Ins::MaxD(to, a, b) => {
                    let (a, b) = (d!(a), d!(b));
                    if a.is_nan() || b.is_nan() {
                        back!();
                    }
                    d[to as usize & R] = if b > a { b } else { a };
                }
                Ins::NegD(to, x) => d[to as usize & R] = -d!(x),
                Ins::Fun(g, to, x) => {
                    let x = d!(x);
                    d[to as usize & R] = match g {
                        F::Abs => x.abs(),
                        F::Exp => x.exp(),
                        F::Floor => x.floor(),
                        F::Ceiling => x.ceil(),
                        F::Sqrt if x >= 0.0 => x.sqrt(),
                        F::Log if x >= 0.0 => x.ln(),
                        _ => back!(),
                    };
                }
                Ins::AddI(to, a, b) => whole!(to, a, b, checked_add),
                Ins::SubI(to, a, b) => whole!(to, a, b, checked_sub),
                Ins::MulI(to, a, b) => whole!(to, a, b, checked_mul),
                Ins::Len(to, x) => {
                    let Slot::Val(x) = &self.stack[slot(x)] else {
                        back!()
                    };
                    let (false, Ok(n)) = (x.holds_fn(), i32::try_from(x.len())) else {
                        back!()
                    };
                    i[to as usize & R] = n;
                }
                Ins::At2(to, x, r, c) => {
                    let (r, c) = (just!(I, r), just!(I, c));
                    let Slot::Val(x) = &self.stack[slot(x)] else {
                        back!()
                    };
                    let nr = x.nrow().unwrap_or(0) as usize;
                    let (r, c) = (r as usize, c as usize);
                    // (a number below 1 is a large one here)
                    if r.wrapping_sub(1) >= nr || c.wrapping_sub(1) >= x.len() / nr {
                        back!();
                    }
                    let Ok(at) = i32::try_from(r + nr * (c - 1)) else {
                        back!()
                    };
                    i[to as usize & R] = at;
                }
                Ins::GetD(to, x, k) => d[to as usize & R] = get!(Dv, x, k),
                Ins::GetI(to, x, k) => i[to as usize & R] = get!(Iv, x, k),
                Ins::GetL(to, x, k) => i[to as usize & R] = get!(Lv, x, k),
                Ins::PutD(x, k, v) => put!(Dv, x, k, d!(v)),
                Ins::PutI(x, k, v) => put!(Iv, x, k, i!(v)),
                Ins::PutL(x, k, v) => put!(Lv, x, k, just!(L, v)),
                Ins::LtD(a, b, to, on) => test!(d!(a), d!(b), f64::is_nan, <, to, on),
                Ins::LeD(a, b, to, on) => test!(d!(a), d!(b), f64::is_nan, <=, to, on),
                Ins::EqD(a, b, to, on) => test!(d!(a), d!(b), f64::is_nan, ==, to, on),
                Ins::LtI(a, b, to, on) => test!(i!(a), i!(b), na, <, to, on),
                Ins::LeI(a, b, to, on) => test!(i!(a), i!(b), na, <=, to, on),
                Ins::EqI(a, b, to, on) => test!(i!(a), i!(b), na, ==, to, on),
                Ins::True(x, to, on) => test!(i!(x), 0, na, !=, to, on),
                Ins::Jump(to) => {
                    pc = to as usize;
                    continue;
                }
                Ins::Exec(u) | Ins::Test(u) => {
                    pc = self.instead(&t.units[u as usize], f)?;
                    continue;
                }
                Ins::For(k) => over.push((self.ev(t.over[k as usize], f)?, 0)),
                Ins::Next(to, end) => {
                    let Some((seq, k)) = over.last_mut() else {
                        return Err(Bail);
                    };
                    if *k >= seq.len() {
                        if *k == 0 {
                            self.stack[slot(to)] = Slot::Val(V::Null);
                        }
                        pc = end as usize;
                        continue;
                    }
                    let x = match seq {
                        V::List(l) => l[*k].1.clone(),
                        x => x.get(*k)?,
                    };
                    *k += 1;
                    match (&mut self.stack[slot(to)], x) {
                        (Slot::Val(V::I(o)), V::I(x)) => *o = x,
                        (Slot::Val(V::D(o)), V::D(x)) => *o = x,
                        (o, x) => *o = Slot::Val(x),
                    }
                }
                Ins::End => {
                    over.pop();
                }
                Ins::Turn => self.turn()?,
                Ins::Stop => return Ok(()),
            }
            pc += 1;
        }
    }

    /// A unit by the tree; where to go on.
    #[inline(never)]
    fn instead(&mut self, u: &Unit<'p>, f: u32) -> R<usize> {
        let to = match u.jump {
            Some((to, on)) if self.truth(u.nd, f)? == on => to,
            Some(_) => u.end,
            None => match self.exec(u.nd, f) {
                // (a jump out of the middle of an expression)
                Err(Stop::Break | Stop::Next) => return Err(Bail),
                out => out.map(|()| u.end)?,
            },
        };
        Ok(to as usize)
    }
}
