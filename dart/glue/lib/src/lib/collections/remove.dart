import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir remove = IrNativeFunc(removeImpl);

Eval<Ir> removeImpl(Ir key) => Eval.pure(IrNativeFunc(removeWith(key)));

Eval<Ir> Function(Ir) removeWith(Ir key) =>
    (Ir collection) => shared(
      collection,
      (m) => Eval.pure(wrapMap(m.remove(key))),
      (s) => Eval.pure(wrapSet(s.remove(key))),
    );
