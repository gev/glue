import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir emptyMap = IrEvaluable(emptyMapImpl);

Eval<Ir> emptyMapImpl() => Eval.pure(wrapMap(CollectionMap()));
