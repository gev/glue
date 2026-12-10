import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/data/merge.dart';
import 'package:test/test.dart';

void main() {
  group('Glue.Lib.Data.Merge (merge)', () {
    test('merges objects with incoming fields taking precedence', () {
      final args = [
        IrObject({'name': IrString('new')}),
        IrObject({'name': IrString('old'), 'id': IrInteger(1)}),
      ];
      final result = runEvalSimple(apply(merge, args), emptyEnv());
      result.match((error) => fail('Merge failed: $error'), (value) {
        expect(
          value.$1,
          IrObject({'name': IrString('new'), 'id': IrInteger(1)}),
        );
      });
    });

    test('accepts Void on either side', () {
      final object = IrObject({'id': IrInteger(1)});
      for (final args in [
        [IrVoid(), object],
        [object, IrVoid()],
      ]) {
        final result = runEvalSimple(apply(merge, args), emptyEnv());
        result.match((error) => fail('Merge failed: $error'), (value) {
          expect(value.$1, object);
        });
      }
    });

    test('rejects objects merged with lists', () {
      final result = runEvalSimple(
        apply(merge, [IrObject({}), IrList([])]),
        emptyEnv(),
      );
      expect(result.isLeft, isTrue);
    });
  });
}
