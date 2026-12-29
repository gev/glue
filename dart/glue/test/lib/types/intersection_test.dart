import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/intersection.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  group('intersection', () {
    test('checks both operands in argument order', () {
      final a = wrap(Choices(const [IrInteger(1), IrInteger(2)]));
      final b = wrap(Choices(const [IrInteger(2), IrInteger(3)]));
      final result = run(invoke(intersectionImpl(a), b));
      expect(
        membership(result, const [
          IrInteger(1),
          IrInteger(2),
          IrInteger(3),
          IrInteger(4),
        ]),
        [false, true, false, false],
      );
    });

    test('short-circuits the right predicate', () {
      final bad = wrap(Predicate((_) => fail('Unexpected predicate call')));
      final result = run(invoke(intersectionImpl(one), bad));
      expect(membership(result, const [IrInteger(2)]), [false]);
    });

    test('rejects invalid operands', () {
      rejects(intersectionImpl(const IrVoid()));
      rejects(invoke(intersectionImpl(one), const IrVoid()));
    });
  });
}
