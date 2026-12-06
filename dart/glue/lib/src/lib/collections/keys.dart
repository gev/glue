import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir keys = IrNativeFunc(keysImpl);

Eval<Ir> keysImpl(Ir collection) =>
    withMap(collection, (m) => Eval.pure(IrList(m.keys.toList())));
