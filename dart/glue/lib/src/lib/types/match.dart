import 'package:glue/src/env.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir match = IrSpecial(matchImpl);

typedef Bindings = Map<String, Ir>;

Eval<Ir> matchImpl(List<Ir> args) => switch (args) {
  [final subject, ...final branches] when branches.isNotEmpty => eval(
    subject,
  ).bind((value) => choose(branches, value)),
  _ => failure('Expected a value and match branches'),
};

Eval<Ir> choose(List<Ir> branches, Ir value) => switch (branches) {
  [] => failure('No matching branch'),
  [IrList(:final elements), ...final rest] => switch (elements.unlock) {
    [final pattern, final body] => matchPattern(pattern, value).bind(
      (bindings) => switch (bindings) {
        null => choose(rest, value),
        _ => getEnv().bind((env) {
          final scope = bindings.entries.fold(
            pushFrame(env),
            (scope, entry) => defineVar(entry.key, entry.value, scope),
          );
          return withEnv(scope, eval(body));
        }),
      },
    ),
    _ => failure('Expected a pattern and a branch expression'),
  },
  _ => failure('Expected a pattern and a branch expression'),
};

Eval<Bindings?> matchPattern(Ir pattern, Ir value) {
  if (pattern case IrSymbol(value: '_')) return Eval.pure(<String, Ir>{});
  if (pattern case IrList(:final elements)) {
    if (elements.unlock case [final type, IrObject(:final properties)]) {
      return _matches(type, value).bind(
        (ok) => switch ((ok, value)) {
          (true, IrObject(properties: final fields)) => bindFields(
            fields.unlock,
            properties.unlock,
          ),
          _ => Eval.pure(null),
        },
      );
    }
  }
  return _matches(pattern, value).map((ok) => ok ? <String, Ir>{} : null);
}

Eval<bool> _matches(Ir type, Ir value) =>
    eval(type).bind(schemaOf).bind((schema) => accepts(schema, value));

Eval<Bindings?> bindFields(Map<String, Ir> fields, Map<String, Ir> patterns) {
  final keys = patterns.keys.toList()..sort();

  Eval<Bindings?> next(int index, Bindings vars) {
    if (index == keys.length) return Eval.pure(vars);
    final key = keys[index];
    final value = fields[key];
    if (value == null) return Eval.pure(null);
    return switch (patterns[key]!) {
      IrSymbol(value: '_') => next(index + 1, vars),
      IrSymbol(value: final name) when name.startsWith('?') =>
        switch (vars[name]) {
          null => next(index + 1, {...vars, name: value}),
          final previous when previous == value => next(index + 1, vars),
          _ => Eval.pure(null),
        },
      final expression => eval(expression).bind(
        (expected) =>
            expected == value ? next(index + 1, vars) : Eval.pure(null),
      ),
    };
  }

  return next(0, {});
}
