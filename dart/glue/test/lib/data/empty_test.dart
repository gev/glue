import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart' hide empty;
import 'package:glue/src/lib/data/empty.dart';
import 'package:test/test.dart';

void main() {
  group('data/empty (empty)', () {
    test('recognizes an empty string', () {
      final args = [IrString('')];
      final result = runEvalSimple(apply(empty, args), emptyEnv());
      result.match((error) => fail('empty failed: $error'), (value) {
        expect(value.$1, equals(IrBool(true)));
      });
    });

    test('recognizes a nonempty string', () {
      final args = [IrString('x')];
      final result = runEvalSimple(apply(empty, args), emptyEnv());
      result.match((error) => fail('empty failed: $error'), (value) {
        expect(value.$1, equals(IrBool(false)));
      });
    });

    test('recognizes an empty list', () {
      final args = [IrList([])];
      final result = runEvalSimple(apply(empty, args), emptyEnv());
      result.match((error) => fail('empty failed: $error'), (value) {
        expect(value.$1, equals(IrBool(true)));
      });
    });

    test('recognizes a nonempty list', () {
      final args = [
        IrList([IrInteger(1)]),
      ];
      final result = runEvalSimple(apply(empty, args), emptyEnv());
      result.match((error) => fail('empty failed: $error'), (value) {
        expect(value.$1, equals(IrBool(false)));
      });
    });

    test('recognizes an empty object', () {
      final args = [IrObject({})];
      final result = runEvalSimple(apply(empty, args), emptyEnv());
      result.match((error) => fail('empty failed: $error'), (value) {
        expect(value.$1, equals(IrBool(true)));
      });
    });

    test('recognizes Void as empty', () {
      final args = [IrVoid()];
      final result = runEvalSimple(apply(empty, args), emptyEnv());
      result.match((error) => fail('empty failed: $error'), (value) {
        expect(value.$1, equals(IrBool(true)));
      });
    });
  });
}
