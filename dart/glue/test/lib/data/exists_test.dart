import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart' hide exists;
import 'package:glue/src/lib/data/exists.dart';
import 'package:test/test.dart';

void main() {
  group('data/exists (exists)', () {
    test('returns false for Void', () {
      final args = [IrVoid()];
      final result = runEvalSimple(apply(exists, args), emptyEnv());
      result.match((error) => fail('exists failed: $error'), (value) {
        expect(value.$1, equals(IrBool(false)));
      });
    });

    test('returns false for an empty string', () {
      final args = [IrString('')];
      final result = runEvalSimple(apply(exists, args), emptyEnv());
      result.match((error) => fail('exists failed: $error'), (value) {
        expect(value.$1, equals(IrBool(false)));
      });
    });

    test('returns true for a nonempty string', () {
      final args = [IrString('x')];
      final result = runEvalSimple(apply(exists, args), emptyEnv());
      result.match((error) => fail('exists failed: $error'), (value) {
        expect(value.$1, equals(IrBool(true)));
      });
    });

    test('returns false for an empty list', () {
      final args = [IrList([])];
      final result = runEvalSimple(apply(exists, args), emptyEnv());
      result.match((error) => fail('exists failed: $error'), (value) {
        expect(value.$1, equals(IrBool(false)));
      });
    });

    test('returns true for a nonempty object', () {
      final args = [
        IrObject({'a': IrInteger(1)}),
      ];
      final result = runEvalSimple(apply(exists, args), emptyEnv());
      result.match((error) => fail('exists failed: $error'), (value) {
        expect(value.$1, equals(IrBool(true)));
      });
    });
  });
}
