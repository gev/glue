import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir get = IrNativeFunc(getImpl);

Eval<Ir> getImpl(Ir collection) => Eval.pure(IrNativeFunc(getWith(collection)));

Eval<Ir> Function(Ir) getWith(Ir collection) =>
    (Ir key) => withMap(collection, (m) => Eval.pure(m[key] ?? const IrVoid()));
