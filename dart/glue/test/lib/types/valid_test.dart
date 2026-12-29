import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/valid.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:test/test.dart';

import 'helpers.dart';

void main() {
  test('valid? returns a reusable predicate', () {
    final predicate = run(validImpl(one));
    expect(run(invoke(Eval.pure(predicate), const IrInteger(1))), IrBool(true));
    expect(
      run(invoke(Eval.pure(predicate), const IrInteger(2))),
      IrBool(false),
    );
  });

  test('valid? rejects invalid types', () {
    rejects(validImpl(const IrInteger(1)));
  });

  test('predicate errors propagate', () {
    final bad = wrap(Predicate((_) => throwError(divByZero())));
    rejects(invoke(validImpl(bad), const IrVoid()), 'div-by-zero');
  });
}
