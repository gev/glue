import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir difference = IrNativeFunc(differenceImpl);

Eval<Ir> differenceImpl(Ir exclusions) =>
    Eval.pure(IrNativeFunc(differenceWith(exclusions)));

Eval<Ir> Function(Ir) differenceWith(Ir exclusions) =>
    (Ir collection) => withSetOrVoid(
      exclusions,
      (incoming) => withSetOrVoid(
        collection,
        (target) => Eval.pure(wrapSet(target.difference(incoming))),
      ),
    );
