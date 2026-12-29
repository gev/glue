import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';
import 'package:test/test.dart';

T run<T>(Eval<T> action) => runEvalSimple(
  action,
  emptyEnv(),
).match((error) => fail('$error'), (result) => result.$1);

void rejects<T>(Eval<T> action, [String symbol = 'type-error']) {
  runEvalSimple(action, emptyEnv()).match(
    (error) => expect(error.exception.symbol, symbol),
    (result) => fail('Unexpected success: ${result.$1}'),
  );
}

final one = wrap(Choices([const IrInteger(1)]));

Eval<Ir> invoke(Eval<Ir> action, Ir value) => action.bind(
  (f) => switch (f) {
    IrNativeFunc(:final function) => function(value),
    _ => fail('Expected a unary function'),
  },
);

List<bool> membership(Ir type, List<Ir> values) {
  final schema = run(schemaOf(type));
  return [for (final value in values) run(accepts(schema, value))];
}
