import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/difference.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  group('difference', () {
    test('checks both operands in argument order', () {
      final a = wrap(Choices(const [IrInteger(1), IrInteger(2)]));
      final b = wrap(Choices(const [IrInteger(2), IrInteger(3)]));
      final result = run(invoke(differenceImpl(a), b));
      expect(
        membership(result, const [
          IrInteger(1),
          IrInteger(2),
          IrInteger(3),
          IrInteger(4),
        ]),
        [true, false, false, false],
      );
    });

    test('short-circuits the right predicate', () {
      final bad = wrap(Predicate((_) => fail('Unexpected predicate call')));
      final result = run(invoke(differenceImpl(one), bad));
      expect(membership(result, const [IrInteger(2)]), [false]);
    });

    test('rejects invalid operands', () {
      rejects(differenceImpl(const IrVoid()));
      rejects(invoke(differenceImpl(one), const IrVoid()));
    });
  });
}
