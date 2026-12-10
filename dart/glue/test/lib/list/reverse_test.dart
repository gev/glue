import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/list/reverse.dart';
import 'package:test/test.dart';

void main() {
  group('Glue.Lib.List.Reverse (reverse)', () {
    test('reverses a list', () {
      final args = [
        IrList([IrInteger(1), IrInteger(2), IrInteger(3)]),
      ];
      final result = runEvalSimple(apply(reverse, args), emptyEnv());
      result.match((error) => fail('Reverse failed: $error'), (value) {
        final (res, _) = value;
        expect(res, equals(IrList([IrInteger(3), IrInteger(2), IrInteger(1)])));
      });
    });

    test('reverses an empty list', () {
      final args = [IrList([])];
      final result = runEvalSimple(apply(reverse, args), emptyEnv());
      result.match((error) => fail('Reverse failed: $error'), (value) {
        final (res, _) = value;
        expect(res, equals(IrList([])));
      });
    });

    test('reverses a list with multiple elements', () {
      final args = [
        IrList([
          IrInteger(1),
          IrInteger(2),
          IrInteger(3),
          IrInteger(4),
          IrInteger(5),
        ]),
      ];
      final result = runEvalSimple(apply(reverse, args), emptyEnv());
      result.match((error) => fail('Reverse failed: $error'), (value) {
        final (res, _) = value;
        expect(
          res,
          equals(
            IrList([
              IrInteger(5),
              IrInteger(4),
              IrInteger(3),
              IrInteger(2),
              IrInteger(1),
            ]),
          ),
        );
      });
    });

    test('fails on non-list', () {
      final args = [IrInteger(42)];
      final result = runEvalSimple(apply(reverse, args), emptyEnv());
      expect(result.isLeft, isTrue);
    });

    test('reverses Unicode characters in a string', () {
      final args = [IrString('😀x')];
      final result = runEvalSimple(apply(reverse, args), emptyEnv());
      result.match((error) => fail('reverse failed: $error'), (value) {
        expect(value.$1, equals(IrString('x😀')));
      });
    });

    test('reverses an empty string', () {
      final args = [IrString('')];
      final result = runEvalSimple(apply(reverse, args), emptyEnv());
      result.match((error) => fail('reverse failed: $error'), (value) {
        expect(value.$1, equals(IrString('')));
      });
    });

    test('returns Void for Void', () {
      final args = [IrVoid()];
      final result = runEvalSimple(apply(reverse, args), emptyEnv());
      result.match((error) => fail('reverse failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });
  });
}
