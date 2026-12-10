import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir remove = IrNativeFunc(removeImpl);

Eval<Ir> removeImpl(Ir key) => Eval.pure(IrNativeFunc(removeWith(key)));

Eval<Ir> Function(Ir) removeWith(Ir key) =>
    (Ir collection) => collection is IrVoid
    ? Eval.pure(const IrVoid())
    : collection is IrList
    ? Eval.pure(
        IrList(collection.elements.where((item) => item != key).toList()),
      )
    : shared(
        collection,
        (m) => Eval.pure(wrapMap(m.remove(key))),
        (s) => Eval.pure(wrapSet(s.remove(key))),
      );
