import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/data/get.dart';
import 'package:test/test.dart';

void main() {
  group('data/get (get)', () {
    test('reads an object field', () {
      final args = [
        IrString('id'),
        IrObject({'id': IrInteger(2)}),
      ];
      final result = runEvalSimple(apply(get, args), emptyEnv());
      result.match((error) => fail('get failed: $error'), (value) {
        expect(value.$1, equals(IrInteger(2)));
      });
    });

    test('reads a list position', () {
      final args = [
        IrInteger(1),
        IrList([IrInteger(3), IrInteger(4)]),
      ];
      final result = runEvalSimple(apply(get, args), emptyEnv());
      result.match((error) => fail('get failed: $error'), (value) {
        expect(value.$1, equals(IrInteger(4)));
      });
    });

    test('reads a Unicode character', () {
      final args = [IrInteger(0), IrString('😀x')];
      final result = runEvalSimple(apply(get, args), emptyEnv());
      result.match((error) => fail('get failed: $error'), (value) {
        expect(value.$1, equals(IrString('😀')));
      });
    });

    test('returns Void for an absent field', () {
      final args = [IrString('id'), IrObject({})];
      final result = runEvalSimple(apply(get, args), emptyEnv());
      result.match((error) => fail('get failed: $error'), (value) {
        expect(value.$1, equals(IrVoid()));
      });
    });
  });
}
