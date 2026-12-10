import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/list/insert.dart';
import 'package:test/test.dart';

void main() {
  group('Glue.Lib.List.Insert (insert)', () {
    test('inserts an element into a list', () {
      final args = [
        IrInteger(1),
        IrInteger(9),
        IrList([IrInteger(1), IrInteger(2)]),
      ];
      final result = runEvalSimple(apply(insert, args), emptyEnv());
      result.match((error) => fail('Insert failed: $error'), (value) {
        expect(value.$1, IrList([IrInteger(1), IrInteger(9), IrInteger(2)]));
      });
    });

    test('inserts a substring at a Unicode code point', () {
      final result = runEvalSimple(
        apply(insert, [IrInteger(1), IrString('XY'), IrString('😀x')]),
        emptyEnv(),
      );
      result.match((error) => fail('Insert failed: $error'), (value) {
        expect(value.$1, IrString('😀XYx'));
      });
    });

    test('rejects an index past the end', () {
      final result = runEvalSimple(
        apply(insert, [IrInteger(2), IrString('x'), IrString('a')]),
        emptyEnv(),
      );
      expect(result.isLeft, isTrue);
    });
  });
}
