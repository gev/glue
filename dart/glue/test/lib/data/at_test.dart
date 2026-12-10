import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/data/at.dart';
import 'package:test/test.dart';

void main() {
  group('data/at (at)', () {
    test('reads a Unicode character', () {
      final args = [IrString('😀x'), IrInteger(1)];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrString('x')));
      });
    });

    test('reads the first list element', () {
      final args = [
        IrList([IrInteger(4), IrInteger(5)]),
        IrInteger(0),
      ];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrInteger(4)));
      });
    });

    test('returns Void for an index beyond the list', () {
      final args = [
        IrList([IrInteger(4)]),
        IrInteger(1),
      ];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });

    test('returns Void for a negative index', () {
      final args = [IrString('a'), IrInteger(-1)];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });

    test('reads an object field', () {
      final args = [
        IrObject({'name': IrString('Ada')}),
        IrString('name'),
      ];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrString('Ada')));
      });
    });

    test('returns Void for a missing object field', () {
      final args = [IrObject({}), IrString('name')];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });

    test('returns Void for a Void target', () {
      final args = [IrVoid(), IrInteger(0)];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });

    test('returns Void for a Void accessor', () {
      final args = [IrString('a'), IrVoid()];
      final result = runEvalSimple(apply(at, args), emptyEnv());
      result.match((error) => fail('at failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });
  });
}
