import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/list.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  final good = IrList(const [IrInteger(1), IrInteger(1)]);
  final bad = IrList(const [IrInteger(1), IrInteger(2)]);

  test('List checks each element and rejects non-lists', () {
    expect(membership(run(listImpl(one)), [good, bad, const IrVoid()]), [
      true,
      false,
      false,
    ]);
  });

  test('List Any accepts mixed lists, List Never only the empty list', () {
    final values = [
      IrList([]),
      IrList(const [IrVoid(), IrSymbol('x')]),
    ];
    final never = wrap(Predicate((_) => Eval.pure(false)));
    expect(membership(run(listImpl(wrap(any))), values), [true, true]);
    expect(membership(run(listImpl(never)), values), [true, false]);
  });

  test('nested lists are checked recursively', () {
    final nested = run(listImpl(one).bind(listImpl));
    expect(
      membership(nested, [
        IrList([good]),
        IrList([bad]),
        good,
      ]),
      [true, false, false],
    );
  });

  test('stops at the first mismatch', () {
    final element = wrap(
      Predicate(
        (x) => switch (x) {
          IrVoid() => Eval.pure(false),
          _ => fail('Unexpected element'),
        },
      ),
    );
    final xs = IrList(const [IrVoid(), IrInteger(1)]);
    expect(membership(run(listImpl(element)), [xs]), [false]);
  });

  test('checks long lists without recursive calls per element', () {
    final xs = IrList(List.filled(20000, const IrInteger(1)));
    expect(membership(run(listImpl(one)), [xs]), [true]);
  });

  test('rejects invalid element types', () {
    rejects(listImpl(const IrInteger(1)));
  });
}
