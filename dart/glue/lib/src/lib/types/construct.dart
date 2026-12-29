import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir construct = IrNativeFunc(constructImpl);

Eval<Ir> constructImpl(Ir t) => schemaOf(t).map(
  (schema) => IrNativeFunc(
    (x) => accepts(schema, x).bind(
      (ok) => ok ? Eval.pure(x) : failure('Value does not belong to type'),
    ),
  ),
);
