import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/match.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  const wildcard = IrSymbol('_');
  const x = IrSymbol('?x');
  const a = IrInteger(1);
  const b = IrInteger(2);

  test('first matching branch wins without evaluating other bodies', () {
    final result = run(
      matchImpl([
        a,
        IrList([one, b]),
        IrList([wildcard, const IrSymbol('missing')]),
      ]),
    );
    expect(result, b);
  });

  test('wildcard is a fallback', () {
    expect(
      run(
        choose([
          IrList([one, b]),
          IrList([wildcard, a]),
        ], b),
      ),
      a,
    );
  });

  test('checks repeated bindings and ignores wildcard fields', () {
    final pattern = {'a': x, 'b': x, 'c': wildcard};
    expect(run(bindFields({'a': a, 'b': a, 'c': b}, pattern)), {'?x': a});
    expect(run(bindFields({'a': a, 'b': b, 'c': b}, pattern)), isNull);
    expect(run(bindFields({'a': a, 'b': a}, pattern)), isNull);
  });

  test('reports missing and malformed branches', () {
    rejects(matchImpl([a]));
    rejects(
      choose([
        IrList([one, b]),
      ], b),
    );
    rejects(
      choose([
        IrList([one]),
      ], b),
    );
    rejects(choose([a], b));
  });
}
