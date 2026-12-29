import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/type.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  test('type binds an enumeration and returns void', () {
    final action = declareImpl(const [
      IrSymbol('Digit'),
      IrInteger(1),
      IrInteger(2),
    ]);
    final (result, env) = run(action.bind((x) => getEnv().map((e) => (x, e))));
    expect(result, const IrVoid());
    final digit = lookupLocal('Digit', env)!;
    expect(membership(digit, const [IrInteger(2), IrInteger(3)]), [
      true,
      false,
    ]);
  });

  test('rejects empty definitions, duplicate and mixed alternatives', () {
    rejects(declareImpl(const [IrSymbol('Empty')]));
    rejects(build(const [IrInteger(1), IrInteger(1)]));
    rejects(build([one, const IrInteger(2)]));
  });

  test('validates family parameters', () {
    const name = IrSymbol('T');
    const x = IrSymbol('x');
    rejects(
      declareImpl([
        IrList([name, x, x]),
        one,
      ]),
    );
    rejects(
      declareImpl([
        IrList([name, const IrInteger(1)]),
        one,
      ]),
    );
    rejects(
      declareImpl([
        IrList([name]),
        one,
      ]),
    );
  });

  test('creates a type from a field schema', () {
    final schema = run(
      build([
        IrObject({'x': one}),
      ]),
    );
    expect(
      membership(schema, [
        IrObject({'x': const IrInteger(1)}),
      ]),
      [true],
    );
  });

  test('a family captures its lexical environment', () {
    final signature = IrList(const [IrSymbol('T'), IrSymbol('n')]);
    final action = defineVarEval('base', one)
        .bind((_) => declareImpl([signature, const IrSymbol('base')]))
        .bind((_) => defineVarEval('base', const IrVoid()))
        .bind((_) => eval(IrList(const [IrSymbol('T'), IrInteger(2)])));
    expect(membership(run(action), const [IrInteger(1)]), [true]);
  });
}
