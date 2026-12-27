// The variadic functions of base, in utils.c

B_list B_mk_list(int len,...);

B_dict B_mk_dict(int len, B_Hashable w,...);

B_set B_mk_set(int len, B_Hashable w,...);
