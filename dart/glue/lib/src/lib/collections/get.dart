import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir get = IrNativeFunc(getImpl);

Eval<Ir> getImpl(Ir key) => Eval.pure(IrNativeFunc(getWith(key)));

Eval<Ir> Function(Ir) getWith(Ir key) =>
    (Ir collection) =>
        withMap(collection, (m) => Eval.pure(m[key] ?? const IrVoid()));
