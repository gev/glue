import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/list/range.dart';
import 'package:test/test.dart';

void main() {
  group('list/range (range)', () {
    test('creates an ascending range', () {
      final args = [IrInteger(1), IrInteger(4)];
      final result = runEvalSimple(apply(range, args), emptyEnv());
      result.match((error) => fail('range failed: $error'), (value) {
        expect(
          value.$1,
          equals(IrList([IrInteger(1), IrInteger(2), IrInteger(3)])),
        );
      });
    });

    test('creates a descending range', () {
      final args = [IrInteger(5), IrInteger(1)];
      final result = runEvalSimple(apply(range, args), emptyEnv());
      result.match((error) => fail('range failed: $error'), (value) {
        expect(
          value.$1,
          equals(
            IrList([IrInteger(5), IrInteger(4), IrInteger(3), IrInteger(2)]),
          ),
        );
      });
    });

    test('returns an empty list for equal endpoints', () {
      final args = [IrInteger(3), IrInteger(3)];
      final result = runEvalSimple(apply(range, args), emptyEnv());
      result.match((error) => fail('range failed: $error'), (value) {
        expect(value.$1, equals(IrList([])));
      });
    });

    test('returns an empty list for a step away from the stop', () {
      final args = [IrInteger(1), IrInteger(5), IrInteger(-1)];
      final result = runEvalSimple(apply(range, args), emptyEnv());
      result.match((error) => fail('range failed: $error'), (value) {
        expect(value.$1, equals(IrList([])));
      });
    });

    test('creates a range with a step', () {
      final args = [IrInteger(0), IrInteger(5), IrInteger(2)];
      final result = runEvalSimple(apply(range, args), emptyEnv());
      result.match((error) => fail('range failed: $error'), (value) {
        expect(
          value.$1,
          equals(IrList([IrInteger(0), IrInteger(2), IrInteger(4)])),
        );
      });
    });
  });
}
