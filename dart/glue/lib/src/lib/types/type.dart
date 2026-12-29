import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/builtin/lambda.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir declare = IrSpecial(declareImpl);

Eval<Ir> declareImpl(List<Ir> args) => switch (args) {
  [IrSymbol(value: final name), ...final body] when body.isNotEmpty => _define(
    name,
    build(body),
  ),
  [IrList(:final elements), ...final body] when body.isNotEmpty =>
    switch (elements.unlock) {
      [IrSymbol(value: final name), ...final params] when params.isNotEmpty =>
        extractSymbols(params).match(
          (_) => failure('Expected parameter names'),
          (names) => names.toSet().length != names.length
              ? failure('Duplicate type parameter')
              : _define(
                  name,
                  makeClosure(names, [
                    // Build after the closure has bound its parameters.
                    IrList([IrNativeFunc((_) => build(body)), const IrVoid()]),
                  ]),
                ),
        ),
      _ => failure('Expected a type name and a nonempty definition'),
    },
  _ => failure('Expected a type name and a nonempty definition'),
};

Eval<Ir> _define(String name, Eval<Ir> action) => action.bind(
  (value) => defineVarEval(name, value).map((_) => const IrVoid()),
);

bool _literal(Ir x) => switch (x) {
  IrSymbol() || IrInteger() || IrFloat() || IrString() || IrBool() => true,
  _ => false,
};

Eval<Ir> build(List<Ir> args) => sequenceAll(args.map(eval).toList()).bind(
  (values) => switch (values) {
    [] => failure('Expected a nonempty definition'),
    [IrObject(:final properties)] => _record(properties.unlock),
    [final x] when !_literal(x) => schemaOf(x).map(wrap),
    _ when !values.every(_literal) => failure('Expected literal alternatives'),
    _ when values.toSet().length != values.length => failure(
      'Duplicate alternative',
    ),
    _ => Eval.pure(wrap(Choices(values))),
  },
);

Eval<Ir> _record(Map<String, Ir> fields) {
  final keys = fields.keys.toList()..sort();
  return sequenceAll(
    keys.map((k) => schemaOf(fields[k]!)).toList(),
  ).map((schemas) => wrap(RecordSchema(Map.fromIterables(keys, schemas))));
}
