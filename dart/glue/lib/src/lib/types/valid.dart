import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir valid = IrNativeFunc(validImpl);

Eval<Ir> validImpl(Ir t) => schemaOf(
  t,
).map((schema) => IrNativeFunc((x) => accepts(schema, x).map(IrBool.new)));
