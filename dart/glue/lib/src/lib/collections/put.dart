import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir put = IrNativeFunc(putImpl);

Eval<Ir> putImpl(Ir collection) => Eval.pure(IrNativeFunc(putWith(collection)));

Eval<Ir> Function(Ir) putWith(Ir collection) =>
    (Ir key) => Eval.pure(IrNativeFunc(putValue(collection, key)));

Eval<Ir> Function(Ir) putValue(Ir collection, Ir key) =>
    (Ir value) =>
        withMap(collection, (m) => Eval.pure(wrapMap(m.add(key, value))));
