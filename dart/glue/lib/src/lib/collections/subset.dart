import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir subset = IrNativeFunc(subsetImpl);

Eval<Ir> subsetImpl(Ir collection) =>
    Eval.pure(IrNativeFunc(subsetWith(collection)));

Eval<Ir> Function(Ir) subsetWith(Ir collection) =>
    (Ir key) => withSet(
      collection,
      (left) =>
          withSet(key, (right) => Eval.pure(IrBool(right.containsAll(left)))),
    );
