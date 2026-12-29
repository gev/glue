import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir union = IrNativeFunc(unionImpl);

Eval<Ir> unionImpl(Ir t) => binary(Union.new, t);
