import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir complement = IrNativeFunc(complementImpl);

Eval<Ir> complementImpl(Ir t) =>
    schemaOf(t).map((schema) => wrap(Difference(any, schema)));
