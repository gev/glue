import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/data/size.dart';
import 'package:test/test.dart';

void main() {
  group('data/size (size)', () {
    test('counts object fields', () {
      final args = [
        IrObject({'a': IrInteger(1), 'b': IrInteger(2)}),
      ];
      final result = runEvalSimple(apply(size, args), emptyEnv());
      result.match((error) => fail('size failed: $error'), (value) {
        expect(value.$1, equals(IrInteger(2)));
      });
    });

    test('counts an empty object', () {
      final args = [IrObject({})];
      final result = runEvalSimple(apply(size, args), emptyEnv());
      result.match((error) => fail('size failed: $error'), (value) {
        expect(value.$1, equals(IrInteger(0)));
      });
    });

    test('counts Void as zero', () {
      final args = [IrVoid()];
      final result = runEvalSimple(apply(size, args), emptyEnv());
      result.match((error) => fail('size failed: $error'), (value) {
        expect(value.$1, equals(IrInteger(0)));
      });
    });
  });
}
