import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/list/head.dart';
import 'package:test/test.dart';

void main() {
  group('Glue.Lib.List.Head (head)', () {
    test('returns the first element of a list', () {
      final args = [
        IrList([IrInteger(1), IrInteger(2), IrInteger(3)]),
      ];
      final result = runEvalSimple(apply(head, args), emptyEnv());
      result.match((error) => fail('Head failed: $error'), (value) {
        final (res, _) = value;
        expect(res, equals(IrInteger(1)));
      });
    });

    test('fails on non-list', () {
      final args = [IrInteger(42)];
      final result = runEvalSimple(apply(head, args), emptyEnv());
      expect(result.isLeft, isTrue);
    });

    test('returns the first Unicode character', () {
      final args = [IrString('😀x')];
      final result = runEvalSimple(apply(head, args), emptyEnv());
      result.match((error) => fail('head failed: $error'), (value) {
        expect(value.$1, equals(IrString('😀')));
      });
    });

    test('returns Void for an empty string', () {
      final args = [IrString('')];
      final result = runEvalSimple(apply(head, args), emptyEnv());
      result.match((error) => fail('head failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });
  });
}
