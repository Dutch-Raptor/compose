//! Direct native-iterator unit tests: these APIs are runtime-only and cannot
//! currently be reached through a statically checked source program.
use crate::{Machine, test::TestWorld};
use compose_library::Value;
use compose_library::foundations::args::Args;
use compose_library::foundations::iterator::{IterValue, ValueIterator};
use compose_library::foundations::types::func::NativeFunc;
use compose_library::foundations::types::{Func, RangeValue};
use compose_syntax::Span;

fn range(vm: &mut Machine, end: Option<i64>) -> IterValue {
    RangeValue::new(Some(Value::Int(0)), end.map(Value::Int), false)
        .unwrap()
        .iter(vm)
        .unwrap()
}
fn method(vm: &mut Machine, receiver: IterValue, name: &str, arguments: Vec<Value>) -> IterValue {
    let receiver = Value::Iterator(receiver);
    let func = receiver
        .ty()
        .scope()
        .get(name)
        .unwrap()
        .read()
        .clone()
        .cast::<Func>()
        .unwrap();
    func.call(
        vm,
        Args::new(Span::detached(), std::iter::once(receiver).chain(arguments)),
    )
    .unwrap()
    .cast()
    .unwrap()
}
fn expect(iter: &IterValue, vm: &mut Machine, values: &[i64], ended: bool) {
    for value in values {
        assert_eq!(iter.next(vm).unwrap(), Some(Value::Int(*value)));
    }
    if ended {
        assert_eq!(iter.next(vm).unwrap(), None);
    }
}
#[compose_macros::func(runtime_only)]
fn twice(value: i64) -> i64 {
    value * 2
}
#[compose_macros::func(runtime_only)]
fn below_three(value: i64) -> bool {
    value % 2 == 0 || value < 3
}

#[test]
fn test_unbounded_range_iterator() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, None);
    expect(&iter, &mut vm, &[0, 1], false);
    for (skip, value) in [(0, 2), (1, 4), (1, 6), (9, 16)] {
        assert_eq!(iter.nth(&mut vm, skip).unwrap(), Some(Value::Int(value)));
    }
}
#[test]
fn test_bounded_range_iterator() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, Some(3));
    expect(&iter, &mut vm, &[0, 1, 2], true);
}
#[test]
fn test_empty_range_iterator() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, Some(0));
    expect(&iter, &mut vm, &[], true);
}
#[test]
fn test_step_by_iterator() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, Some(35));
    let iter = method(&mut vm, iter, "step_by", vec![Value::Int(2)]);
    expect(&iter, &mut vm, &[0, 2, 4], false);
    for (skip, value) in [(0, 6), (1, 10), (1, 14), (9, 34)] {
        assert_eq!(iter.nth(&mut vm, skip).unwrap(), Some(Value::Int(value)));
    }
    assert_eq!(iter.next(&mut vm).unwrap(), None);
}
#[test]
fn test_take_iter() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, Some(10));
    let iter = method(&mut vm, iter, "take", vec![Value::Int(5)]);
    expect(&iter, &mut vm, &[0, 1, 2, 3, 4], true);
}
#[test]
fn test_skip_iter() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, Some(10));
    let iter = method(&mut vm, iter, "skip", vec![Value::Int(5)]);
    expect(&iter, &mut vm, &[5, 6, 7, 8, 9], true);
}
#[test]
fn test_map_iter() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, Some(3));
    let iter = method(
        &mut vm,
        iter,
        "map",
        vec![Value::Func(Func::from(twice::data()))],
    );
    expect(&iter, &mut vm, &[0, 2, 4], true);
}
#[test]
fn test_take_while_iter() {
    let world = TestWorld::new();
    let mut vm = Machine::new(&world);
    let iter = range(&mut vm, Some(10));
    let iter = method(
        &mut vm,
        iter,
        "take_while",
        vec![Value::Func(Func::from(below_three::data()))],
    );
    expect(&iter, &mut vm, &[0, 1, 2], true);
}
