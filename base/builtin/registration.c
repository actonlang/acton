/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

// classid generation and retrieval ////////////////////////////////////////////////////////

/* 
 * Note that this does not attempt to be thread-safe. 
 * We need to sort out how initialization is to be done.
 */

B_list G_methods;  //key is classid; values are method tables


void $register_force(int classid, $WORD meths) {
  // we require that G_methods is big enough to index it at classid. See register_builtin below.
  G_methods->data[classid] = meths;
  (($SerializableG_class)meths)->$class_id = classid;
}
    
void $register($WORD meths) {
    B_SequenceD_list wit = B_SequenceD_listG_witness;    
    wit->$class->append(wit,G_methods,meths);
    (($SerializableG_class)meths)->$class_id = (int)(G_methods->length - 1);
    //printf("$register class %s at index %d\n", (($SerializableG_class)meths)->$name, G_methods->length-1);
}


/*
 * We do not register rts classid's here, since we want to be able to serialize without including all of rts.o with its  
 * special main and handling of $ROOT. Doing so would complicate testing of builtin types significantly.
 */
void $register_builtin() {
  G_methods = B_listD_new(2*PREASSIGNED); //preallocate space for PREASSIGNED user classes before doubling needed
  // The classes of the tables of dicts, sets and flatdicts
  B_dict_register_tables();
  B_set_register_tables();
  B_flatdict_register_tables();
  // The class structs that base/builtin defines in C. The module
  // initialization of __builtin__ describes the others.
  ACTON_GC_DESCRIBE(&$SerializableG_methods, struct $Serializable, $SerializableG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_NoneTypeG_methods, struct B_NoneType, B_NoneTypeG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$CellG_methods, struct $Cell, $CellG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_tupleG_methods, struct B_tuple, B_tupleG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_strG_methods, struct B_IteratorD_str, B_IteratorD_strG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_bytearrayG_methods, struct B_IteratorD_bytearray, B_IteratorD_bytearrayG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_bytesG_methods, struct B_IteratorD_bytes, B_IteratorD_bytesG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_listG_methods, struct B_IteratorD_list, B_IteratorD_listG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_ilistG_methods, struct B_IteratorD_ilist, B_IteratorD_ilistG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_dictG_methods, struct B_IteratorD_dict, B_IteratorD_dictG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_dict_valuesG_methods, struct B_IteratorD_dict_values, B_IteratorD_dict_valuesG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_dict_itemsG_methods, struct B_IteratorD_dict_items, B_IteratorD_dict_itemsG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_idict_keysG_methods, struct B_IteratorD_idict, B_IteratorD_idictG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_idict_valuesG_methods, struct B_IteratorD_idict, B_IteratorD_idictG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_idict_itemsG_methods, struct B_IteratorD_idict, B_IteratorD_idictG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_flatdict_iterator_methods, B_flatdict_iter, B_flatdict_iterG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_setG_methods, struct B_IteratorD_set, B_IteratorD_setG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_isetG_methods, struct B_IteratorD_iset, B_IteratorD_isetG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_arrayG_methods, struct B_IteratorD_array, B_IteratorD_arrayG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_bitarrayG_methods, struct B_IteratorD_bitarray, B_IteratorD_bitarrayG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_IteratorD_bitsetG_methods, struct B_IteratorD_bitset, B_IteratorD_bitsetG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$SEQG_methods, struct $SEQ, $SEQG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$BRKG_methods, struct $BRK, $BRKG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$CNTG_methods, struct $CNT, $CNTG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$RETG_methods, struct $RET, $RETG_GCFIELDS);
  ACTON_GC_DESCRIBE(&B_HashableD_WORDG_methods, struct B_HashableD_WORD, B_HashableD_WORDG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$ContG_methods, struct $Cont, $ContG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$procG_methods, struct $proc, $procG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$actionG_methods, struct $action, $actionG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$mutG_methods, struct $mut, $mutG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$pureG_methods, struct $pure, $pureG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$EqOptG_methods, struct $EqOpt, $EqOptG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$EqTupleG_methods, struct $EqTuple, $EqTupleG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$OrdTupleG_methods, struct $OrdTuple, $OrdTupleG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$HashableTupleG_methods, struct $HashableTuple, $HashableTupleG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$wEqNoneG_class, struct B_Eq, B_EqG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$ShowOptG_methods, struct $ShowOpt, $ShowOptG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$BoolOptG_methods, struct $BoolOpt, $BoolOptG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$ShowTupleG_methods, struct $ShowTuple, $ShowTupleG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$BoolTupleG_methods, struct $BoolTuple, $BoolTupleG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$wShowNoneG_class, struct B_Show, B_ShowG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$wBoolNoneG_class, struct B_Bool, B_BoolG_GCFIELDS);
  ACTON_GC_DESCRIBE(&$IdentityActorG_methods, struct $IdentityActor, $IdentityActorG_GCFIELDS);
  memset(G_methods->data,0,PREASSIGNED*sizeof($WORD)); // initiate PREASSIGNED first slots to NULL;
  G_methods->length = PREASSIGNED;
  $register_force(NONE_ID,&B_NoneTypeG_methods);
  // $register_force(ATOM_ID,&B_atomG_methods);
  $register_force(INT_ID,&B_intG_methods);
  $register_force(FLOAT_ID,&B_floatG_methods);
  //  $register_force(COMPLEX_ID,&B_complexG_methods);
  $register_force(BOOL_ID,&B_boolG_methods);
  $register_force(STR_ID,&B_strG_methods);
  $register_force(LIST_ID,&B_listG_methods);
  $register_force(ILIST_ID,&B_ilistG_methods);
  $register_force(ARRAY_ID,&B_arrayG_methods);
  $register_force(BITARRAY_ID,&B_bitarrayG_methods);
  $register_force(BITSET_ID,&B_bitsetG_methods);
  $register_force(DICT_ID,&B_dictG_methods);
  $register_force(FLATDICT_ID,&B_flatdictG_methods);
  $register_force(FLATDICTITERATOR_ID,&B_flatdict_iterator_methods);
  $register_force(IDICT_ID,&B_idictG_methods);
  $register_force(SET_ID,&B_setG_methods);
  $register_force(ISET_ID,&B_isetG_methods);
  $register_force(RANGE_ID,&B_rangeG_methods);
  $register_force(TUPLE_ID,&B_tupleG_methods);
  $register_force(BYTEARRAY_ID,&B_bytearrayG_methods);
  $register_force(BYTES_ID,&B_bytesG_methods);
  $register_force(STRITERATOR_ID,&B_IteratorD_strG_methods);
  $register_force(BYTESITERATOR_ID,&B_IteratorD_bytesG_methods);
  $register_force(BYTEARRAYITERATOR_ID,&B_IteratorD_bytearrayG_methods);
  $register_force(LISTITERATOR_ID,&B_IteratorD_listG_methods);
  $register_force(ILISTITERATOR_ID,&B_IteratorD_ilistG_methods);
  $register_force(DICTITERATOR_ID,&B_IteratorD_dictG_methods);
  $register_force(VALUESITERATOR_ID,&B_IteratorD_dict_valuesG_methods);
  $register_force(ITEMSITERATOR_ID,&B_IteratorD_dict_itemsG_methods);
  $register_force(IDICTKEYSITERATOR_ID,&B_IteratorD_idict_keysG_methods);
  $register_force(IDICTVALUESITERATOR_ID,&B_IteratorD_idict_valuesG_methods);
  $register_force(IDICTITEMSITERATOR_ID,&B_IteratorD_idict_itemsG_methods);
  $register_force(SETITERATOR_ID,&B_IteratorD_setG_methods);
  $register_force(ISETITERATOR_ID,&B_IteratorD_isetG_methods);
  $register_force(BITARRAYITERATOR_ID,&B_IteratorD_bitarrayG_methods);
  $register_force(BITSETITERATOR_ID,&B_IteratorD_bitsetG_methods);
  $register_force(ARRAYITERATOR_ID,&B_IteratorD_arrayG_methods);
  // $register_force(RANGEITERATOR_ID,&B_IteratorD_rangeG_methods);
  // $register_force(ENUMERATEITERATOR_ID,&B_IteratorD_enumerateG_methods);
  // $register_force(FILTERITERATOR_ID,&B_IteratorD_filterG_methods);
  // $register_force(MAPITERATOR_ID,&B_IteratorD_mapG_methods);
  // $register_force(ZIPITERATOR_ID,&B_IteratorD_zipG_methods);
  $register_force(BASEEXCEPTION_ID,&B_BaseExceptionG_methods);
  $register_force(SYSTEMEXIT_ID,&B_SystemExitG_methods);
  $register_force(KEYBOARDINTERRUPT_ID,&B_KeyboardInterruptG_methods);
  $register_force(EXCEPTION_ID,&B_ExceptionG_methods);
  $register_force(ASSERTIONERROR_ID,&B_AssertionErrorG_methods);
  $register_force(LOOKUPERROR_ID,&B_LookupErrorG_methods);
  $register_force(INDEXERROR_ID,&B_IndexErrorG_methods);
  $register_force(KEYERROR_ID,&B_KeyErrorG_methods);
  $register_force(MEMORYERROR_ID,&B_MemoryErrorG_methods);
  $register_force(OSERROR_ID,&B_OSErrorG_methods);
  $register_force(RUNTIMEERROR_ID,&B_RuntimeErrorG_methods);
  $register_force(NOTIMPLEMENTEDERROR_ID,&B_NotImplementedErrorG_methods);
  $register_force(VALUEERROR_ID,&B_ValueErrorG_methods);
  //  $register_builtin_protocols();
  $register_force(SEQ_ID,&$SEQG_methods);
  $register_force(BRK_ID,&$BRKG_methods);
  $register_force(CNT_ID,&$CNTG_methods);
  $register_force(RET_ID,&$RETG_methods);
  $register_force(I8_ID,&B_i8G_methods);
  $register_force(I16_ID,&B_i16G_methods);
  $register_force(I32_ID,&B_i32G_methods);
  $register_force(I64_ID,&B_intG_methods);
  $register_force(U1_ID,&B_u1G_methods);
  $register_force(U8_ID,&B_u8G_methods);
  $register_force(U16_ID,&B_u16G_methods);
  $register_force(U32_ID,&B_u32G_methods);
  $register_force(U64_ID,&B_u64G_methods);
  $register_force(BIGINT_ID,&B_bigintG_methods);
  $register_force(CPTR_ID,&B_cptrG_methods);
  $register_force(EQOPT_ID,&$EqOptG_methods);
  $register_force(EQTUPLE_ID,&$EqTupleG_methods);
  $register_force(ORDTUPLE_ID,&$OrdTupleG_methods);
  $register_force(HASHABLETUPLE_ID,&$HashableTupleG_methods);
  $register_force(WEQNONE_ID,&$wEqNoneG_class);
  $register_force(IDENTITYACTOR_ID,&$IdentityActorG_methods);
  $register_force(SHOWOPT_ID,&$ShowOptG_methods);
  $register_force(BOOLOPT_ID,&$BoolOptG_methods);
  $register_force(SHOWTUPLE_ID,&$ShowTupleG_methods);
  $register_force(BOOLTUPLE_ID,&$BoolTupleG_methods);
  $register_force(WSHOWNONE_ID,&$wShowNoneG_class);
  $register_force(WBOOLNONE_ID,&$wBoolNoneG_class);
}


bool issubtype(int sub_id, int ancestor_id) {
  if (sub_id == ancestor_id)
    return true;
  $SuperG_class c =  ($SuperG_class)$GET_METHODS(sub_id)->$superclass;
  while(c)
    if(c->$class_id == ancestor_id)
      return true;
    else
      c = c->$superclass;
  return false;
}
