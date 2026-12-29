import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/union.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  group('union', () {
    test('checks both operands in argument order', () {
      final a = wrap(Choices(const [IrInteger(1), IrInteger(2)]));
      final b = wrap(Choices(const [IrInteger(2), IrInteger(3)]));
      final result = run(invoke(unionImpl(a), b));
      expect(
        membership(result, const [
          IrInteger(1),
          IrInteger(2),
          IrInteger(3),
          IrInteger(4),
        ]),
        [true, true, true, false],
      );
    });

    test('short-circuits the right predicate', () {
      final bad = wrap(Predicate((_) => fail('Unexpected predicate call')));
      final result = run(invoke(unionImpl(one), bad));
      expect(membership(result, const [IrInteger(1)]), [true]);
    });

    test('rejects invalid operands', () {
      rejects(unionImpl(const IrVoid()));
      rejects(invoke(unionImpl(one), const IrVoid()));
    });
  });
}
