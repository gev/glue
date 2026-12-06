import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir clear = IrNativeFunc(clearImpl);

Eval<Ir> clearImpl(Ir collection) => shared(
  collection,
  (_) => Eval.pure(wrapMap(CollectionMap())),
  (_) => Eval.pure(wrapSet(CollectionSet())),
);
