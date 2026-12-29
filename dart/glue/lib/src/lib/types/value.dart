import 'package:glue/src/either.dart';
import 'package:glue/src/eval.dart';
import 'package:glue/src/eval/exception.dart';
import 'package:glue/src/ir.dart';

/// The structure of a type is retained independently of its membership test.
sealed class Schema {
  const Schema();
}

final class Choices extends Schema {
  final List<Ir> values;
  Choices(List<Ir> values) : values = List.unmodifiable(values);
}

final class RecordSchema extends Schema {
  final Map<String, Schema> fields;
  RecordSchema(Map<String, Schema> fields) : fields = Map.unmodifiable(fields);
}

final class Predicate extends Schema {
  final Eval<bool> Function(Ir) check;
  const Predicate(this.check);
}

final class ListOf extends Schema {
  final Schema element;
  const ListOf(this.element);
}

final class Union extends Schema {
  final Schema left;
  final Schema right;
  const Union(this.left, this.right);
}

final class Intersection extends Schema {
  final Schema left;
  final Schema right;
  const Intersection(this.left, this.right);
}

final class Difference extends Schema {
  final Schema left;
  final Schema right;
  const Difference(this.left, this.right);
}

final any = Predicate((_) => Eval.pure(true));

Ir wrap(Schema schema) => IrNativeValue(hostValue(schema));

Eval<T> failure<T>(String message) =>
    throwError(RuntimeException('type-error', IrString(message)));

Eval<Schema> schemaOf(Ir value) => switch (value) {
  IrNativeValue(value: Value(value: final Schema schema)) => Eval.pure(schema),
  IrNativeFunc() ||
  IrClosure() => Eval.pure(Predicate((x) => testPredicate(value, x))),
  _ => failure('Expected a type or predicate'),
};

Eval<bool> testPredicate(Ir predicate, Ir value) {
  // apply evaluates arguments. A symbol or list must remain data here.
  final literal = IrList([IrSpecial((_) => Eval.pure(value)), const IrVoid()]);
  return apply(predicate, [literal]).bind(
    (result) => switch (result) {
      IrBool(:final value) => Eval.pure(value),
      _ => failure('Expected a boolean result from predicate'),
    },
  );
}

Eval<bool> accepts(Schema schema, Ir value) => switch ((schema, value)) {
  (Choices(:final values), _) => Eval.pure(values.contains(value)),
  (Predicate(:final check), _) => check(value),
  (ListOf(:final element), IrList(:final elements)) => _all(
    elements.map((x) => accepts(element, x)),
  ),
  (ListOf(), _) => Eval.pure(false),
  (RecordSchema(:final fields), IrObject(:final properties))
      when fields.length == properties.length &&
          fields.keys.every(properties.containsKey) =>
    _all(fields.entries.map((e) => accepts(e.value, properties[e.key]!))),
  (RecordSchema(), _) => Eval.pure(false),
  (Union(:final left, :final right), _) => accepts(
    left,
    value,
  ).bind((ok) => ok ? Eval.pure(true) : accepts(right, value)),
  (Intersection(:final left, :final right), _) => accepts(
    left,
    value,
  ).bind((ok) => ok ? accepts(right, value) : Eval.pure(false)),
  (Difference(:final left, :final right), _) => accepts(
    left,
    value,
  ).bind((ok) => ok ? accepts(right, value).map((b) => !b) : Eval.pure(false)),
};

// Keep the evaluation stack bounded even for long lists of measurements.
Eval<bool> _all(Iterable<Eval<bool>> checks) => Eval((runtime) {
  for (final check in checks) {
    switch (runEval(check, runtime)) {
      case Right(value: (true, final next)):
        runtime = next;
      case final result:
        return result;
    }
  }
  return Right((true, runtime));
});

Eval<Ir> binary(Schema Function(Schema, Schema) op, Ir left) =>
    schemaOf(left).map(
      (a) =>
          IrNativeFunc((right) => schemaOf(right).map((b) => wrap(op(a, b)))),
    );
