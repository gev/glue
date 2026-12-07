import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir remove = IrNativeFunc(removeImpl);

Eval<Ir> removeImpl(Ir collection) =>
    Eval.pure(IrNativeFunc(removeWith(collection)));

Eval<Ir> Function(Ir) removeWith(Ir collection) =>
    (Ir key) => shared(
      collection,
      (m) => Eval.pure(wrapMap(m.remove(key))),
      (s) => Eval.pure(wrapSet(s.remove(key))),
    );
