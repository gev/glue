import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir put = IrNativeFunc(putImpl);

Eval<Ir> putImpl(Ir key) => Eval.pure(IrNativeFunc(putWith(key)));

Eval<Ir> Function(Ir) putWith(Ir key) =>
    (Ir value) => Eval.pure(IrNativeFunc(putValue(key, value)));

Eval<Ir> Function(Ir) putValue(Ir key, Ir value) =>
    (Ir collection) =>
        withMap(collection, (m) => Eval.pure(wrapMap(m.add(key, value))));
