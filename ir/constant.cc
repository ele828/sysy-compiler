#include "ir/constant.h"

#include "base/logging.h"
#include "ir/constants.h"

namespace sysy {

// static
Value* Constant::GetNullValue(Type* type) {
  if (Type::IsFloat(type)) {
    return ConstantFP::Get(type->context(), 0.f);
  }
  if (Type::IsInt(type)) {
    return ConstantInt::Get(type->context(), 0);
  }
  NOTREACHED();
}

}  // namespace sysy
