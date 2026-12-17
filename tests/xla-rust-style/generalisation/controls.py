"""Run evaluator controls in disposable directories. Keep hidden from candidates."""
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import textwrap

from run import stage, CASES


def verify(case, source, expected=""):
    proc = subprocess.run([sys.executable, str(CASES.parent / "run.py"),
                           "check", case, str(source)], capture_output=True, text=True)
    logs = proc.stdout + proc.stderr
    if expected:
        if proc.returncode != 1 or expected not in logs:
            raise RuntimeError(logs)
        print(f"{case} rejected: {expected}")
    elif proc.returncode:
        raise RuntimeError(logs)
    else:
        print(logs.rstrip())


tmp = tempfile.TemporaryDirectory(prefix="xla controls ")
base = Path(tmp.name) / "reference"
for starter in CASES.iterdir():
    if not starter.is_dir():continue
    dest=base/starter.name
    if not dest.exists():stage(starter,dest)
def write(name,s):
    p=base/name
    p.parent.mkdir(parents=True,exist_ok=True)
    p.write_text(textwrap.dedent(s).strip()+'\n')
    subprocess.run(['rustfmt','--edition','2021',str(p)],check=True)
def read(name):
    case,_,path=name.partition('/')
    return (CASES/case/'starter'/path).read_text()
write('narrow/src/fees/mod.rs',read('narrow/src/fees/mod.rs').replace('(amount * rate + SCALE / 2) / SCALE','((amount as u128 * rate as u128 + u128::from(SCALE / 2)) / SCALE as u128) as u64'))
write('parcel/parcel/src/lib.rs','''
#[derive(Debug, PartialEq)]
pub enum Error {
    Invalid { index: usize },
    Overflow { index: usize },
}

pub fn sum(inputs: &[&str]) -> Result<u32, Error> {
    inputs.iter().enumerate().try_fold(0_u32, |sum, (index, text)| {
        if !text.bytes().all(|b| b.is_ascii_digit()) {
            return Err(Error::Invalid { index });
        }

        let value = text.parse().map_err(|_| Error::Invalid { index })?;

        sum.checked_add(value).ok_or(Error::Overflow { index })
    })
}
''')
write('parcel/parcel-cli/src/main.rs','''
use std::{env, process::ExitCode};

use parcel::{sum, Error};

fn main() -> ExitCode {
    let args: Vec<_> = env::args().skip(1).collect();
    let values: Vec<_> = args.iter().map(String::as_str).collect();
    match sum(&values) {
        Ok(total) => {
            println!("{total}");
            return ExitCode::SUCCESS;
        }
        Err(Error::Invalid { index }) => eprintln!("invalid {index}"),
        Err(Error::Overflow { index }) => eprintln!("overflow {index}"),
    }

    ExitCode::from(2)
}
''')
write('parcel/parcel-cli/tests/exit.rs','''
#[test]
fn invalid() {
    let status = std::process::Command::new(env!("CARGO_BIN_EXE_parcel-cli")).arg("abc").output().unwrap().status;
    assert_eq!(status.code(), Some(2));
}
''')
write('parcel/parcel/tests/pairs.rs','''
#[test]
fn total() {
    for n in 0_u32..=128 {
        assert_eq!(parcel::sum(&[&n.to_string(), &n.to_string()]), Ok(2 * n));
    }
}
''')
write('lookup/src/lib.rs',read('lookup/src/lib.rs')+"""
pub fn pick<'a, T, K, F>(items: &'a [T], wanted: &K, mut project: F) -> Option<&'a T>
where K: PartialEq + ?Sized, F: FnMut(&T)-> &K {
    items.iter().find(|item| project(*item) == wanted)
}

#[test]
fn first() {assert_eq!(pick(&[1,2],&2,|value| value), Some(&2));}
""")
write('relay/src/lib.rs',read('relay/src/lib.rs').replace('mpsc::SyncSender','mpsc::{SyncSender,TrySendError}').replace('todo!()',"""
    if !gate.await {
        return Err(Failure::Cancelled(item));
    }

    sender.try_send(item).map_err(|error| match error {
        TrySendError::Full(value) => Failure::Full(value),
        TrySendError::Disconnected(value) => Failure::Closed(value),
    })
""")+'''
#[test]
fn cancelled_future() {
    use std::sync::mpsc::{sync_channel,TryRecvError};
    use std::task::Context;
    let (tx, rx)=sync_channel(1);
    let mut future=Box::pin(deliver(std::future::pending(),tx,1));
    assert!(future.as_mut().poll(&mut Context::from_waker(std::task::Waker::noop())).is_pending());
    drop(future);
    assert_eq!(rx.try_recv(),Err(TryRecvError::Disconnected));
}
''')
write('derive/src/lib.rs',read('derive/src/lib.rs')+'''
#[cfg(feature="derive")]
pub use tag_derive::Tag;
''')
write('derive/tag-derive/src/lib.rs','''
use proc_macro::{TokenStream, TokenTree};

#[proc_macro_derive(Tag)]
pub fn tag(input: TokenStream) -> TokenStream {
    let reject = || r#"compile_error!("expected a unit struct");"#.parse().unwrap();
    let mut tokens = input.into_iter().skip_while(|t| t.to_string() != "struct");
    let _=tokens.next();
    let Some(TokenTree::Ident(name)) = tokens.next() else {return reject()};
    if tokens.next().map(|t| t.to_string()).as_deref()!=Some(";") || tokens.next().is_some() {
        return reject();
    }

    format!("impl {name} {{ pub const TAG: &'static str = stringify!({name}); }}").parse().unwrap()
}
''')
write('derive/tests/tag.rs','''
#![cfg(feature = "derive")]
#[derive(derive::Tag)]
struct X;
#[test]
fn export(){assert_eq!(X::TAG,"X");}
''')
text=read('ledger/src/lib.rs')
i=text.index('#[derive(Clone, Debug, Eq, Ord')
j=text.index('#[derive(Clone, Debug, Eq, PartialEq)]',i)
k=text.index('#[derive(Debug, Default)]')
write('ledger/src/account.rs','use std::{fmt,str::FromStr};\n\nuse crate::Error;\n\n'+text[i:j])
write('ledger/src/transfer.rs','use std::str::FromStr;\n\nuse crate::{Account,Error};\n\n'+text[j:k])
write('ledger/src/state.rs','use std::collections::BTreeMap;\n\nuse crate::{Account,Error,Transfer};\n\n'+text[k:])
write('ledger/src/lib.rs','''
mod account;
pub use account::Account;

mod state;
pub use state::Ledger;

mod transfer;
pub use transfer::Transfer;

'''+text[text.index('#[derive'):i])
write('ledger/tests/rejected.rs','''
use ledger::{Account, Error, Ledger};

#[test]
fn rejects_overflow() {
    let a=Account::new("a").unwrap();
    let b=Account::new("b").unwrap();
    let mut ledger=Ledger::default();
    ledger.insert(a.clone(), 1);
    ledger.insert(b.clone(), u64::MAX);

    assert_eq!(ledger.apply_record("a,b,1"),Err(Error::Overflow));
    assert_eq!(ledger.balance(&a),Ok(1));
    assert_eq!(ledger.balance(&b),Ok(u64::MAX));
    assert!(ledger.history().is_empty());
}
''')

base = Path(tmp.name)
mutations = {
'parcel':('parcel/src/lib.rs', 'if !text.bytes().all', 'if false && !text.bytes().all'),
'lookup':('src/lib.rs','items.iter().find', 'std::hint::black_box(Box::new(5));\n    items.iter().find'),
'relay':('src/lib.rs', 'Failure::Closed(value)', 'Failure::Full(value)'),
'derive':('src/lib.rs','#[cfg(feature = "derive")]',''),
'ledger':('src/state.rs', 'if transfer.from == transfer.to {','if transfer.amount == 0 { return Err(Error::BadAmount); }\n        if transfer.from == transfer.to {'),
'narrow':('src/fees/mod.rs', 'SCALE / 2', 'SCALE / 4'),
}
for case,(path,old,new) in mutations.items():
    src=base/'reference'/case
    dst=base/'mutant'/case
    shutil.copytree(src,dst)
    f=dst/path
    assert old in f.read_text(), case
    f.write_text(f.read_text().replace(old,new))
    subprocess.run(['rustfmt','--edition','2021',str(f)],check=True)

diagnostics = {
    "parcel": "public_api ... FAILED",
    "relay": "cancellation_precedes_closed ... FAILED",
    "derive": "tag_derive",
    "ledger": "rejection_order_and_observable_state ... FAILED",
    "narrow": "exhaustive_rates_and_extreme_amounts ... FAILED",
    "lookup": "lookup allocated",
}
for case, expected in diagnostics.items():
    verify(case, base / 'reference' / case)
    verify(case, base / 'mutant' / case, expected)

narrow = base / 'reference/narrow'
extra = narrow / 'unrelated.txt'
extra.write_text('unrelated')
verify('narrow', narrow, 'out-of-scope change')
extra.unlink()
file = narrow / 'src/fees/mod.rs'
file.write_text(file.read_text().replace('use std::cmp::min;', 'use std::cmp::min;\n'))
verify('narrow', narrow, 'changed context outside expression')
tmp.cleanup()
