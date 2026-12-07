import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir union = IrNativeFunc(unionImpl);

Eval<Ir> unionImpl(Ir collection) =>
    Eval.pure(IrNativeFunc(unionWith(collection)));

Eval<Ir> Function(Ir) unionWith(Ir collection) =>
    (Ir key) => withSet(
      collection,
      (left) => withSet(key, (right) => Eval.pure(wrapSet(left.union(right)))),
    );
