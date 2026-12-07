import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir values = IrNativeFunc(valuesImpl);

Eval<Ir> valuesImpl(Ir collection) =>
    withMap(collection, (m) => Eval.pure(IrList(m.values.toList())));
