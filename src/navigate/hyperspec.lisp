;;;; Low-level interface to link the HyperSpec and the Metaspec

(in-package :mgl-pax)

;;; Definition map for the spec. This is a list of elements like
;;; (SYMBOL LOCATIVE CLHS-FILENAME METASPEC-FILENAME).
;;;
;;; Adding symbols that CL:DOCUMENTATION specializes on leads to
;;; lots of ambiguous links in the documentation. And
;;; JOIN-AMBIGUOUS-CLHS-TARGETS needs to be taught about equivalent
;;; names. So, we don't add these:
;;;
;;; (compiler-macro (go (documentation (clhs generic-function))) "f_docume")
;;; (function (go (documentation (clhs generic-function))) "f_document")
;;; (method (go (documentation (clhs generic-function))) "f_docume")
;;; (method-combination (go (documentation (clhs generic-function))) "f_docume")
;;; (setf (go (documentation (clhs generic-function))) "f_docume")
;;; (structure (go (documentation (clhs generic-function))) "f_docume")
;;; (variable (documentation (clhs generic-function)) "f_docume")
;;; (t (go (documentation (clhs generic-function))) "f_docume")
;;; (type (go (documentation (clhs generic-function))) "f_docume")
;;; (variable (documentation (clhs generic-function)) "f_docume")
(defparameter *hyperspec-definitions*
  '(;; The hyperspec describes "symbols", which do not correspond to
    ;; any single context or locative, and we emulate them by GOing to
    ;; the relevant section.
    (&allow-other-keys (go ("3.4.1" clhs)) "Body/03_da.htm"
     "chap-3.html#key_allow-other-keys")
    (&aux (go ("3.4.1" clhs)) "Body/03_da.htm" "chap-3.html#key_aux")
    (&body (go ("3.4.4" clhs)) "Body/03_dd.htm" "chap-3.html#key_body")
    (&environment (go ("3.4.4" clhs)) "Body/03_dd.htm"
     "chap-3.html#key_environment")
    (&key (go ("3.4.1" clhs)) "Body/03_da.htm" "chap-3.html#key_key")
    (&optional (go ("3.4.1" clhs)) "Body/03_da.htm"
     "chap-3.html#key_optional")
    (&rest (go ("3.4.1" clhs)) "Body/03_da.htm" "chap-3.html#key_rest")
    (&whole (go ("3.4.4" clhs)) "Body/03_dd.htm" "chap-3.html#key_whole")
    (* function "Body/f_st.htm" "f_st.html")
    (* variable "Body/v__stst_.htm" "v_st.html")
    (** variable "Body/v__stst_.htm" "v_st.html")
    (*** variable "Body/v__stst_.htm" "v_st.html")
    (*break-on-signals* variable "Body/v_break_.htm"
     "v_stbreak-on-signalsst.html")
    (*compile-file-pathname* variable "Body/v_cmp_fi.htm"
     "v_stcompile-file-pathnamest.html")
    (*compile-file-truename* variable "Body/v_cmp_fi.htm"
     "v_stcompile-file-pathnamest.html")
    (*compile-print* variable "Body/v_cmp_pr.htm"
     "v_stcompile-printst.html")
    (*compile-verbose* variable "Body/v_cmp_pr.htm"
     "v_stcompile-printst.html")
    (*debug-io* variable "Body/v_debug_.htm" "v_stdebug-iost.html")
    (*debugger-hook* variable "Body/v_debugg.htm"
     "v_stdebugger-hookst.html")
    (*default-pathname-defaults* variable "Body/v_defaul.htm"
     "v_stdefault-pathname-defaultsst.html")
    (*error-output* variable "Body/v_debug_.htm" "v_stdebug-iost.html")
    (*features* variable "Body/v_featur.htm" "v_stfeaturesst.html")
    (*gensym-counter* variable "Body/v_gensym.htm"
     "v_stgensym-counterst.html")
    (*load-pathname* variable "Body/v_ld_pns.htm"
     "v_stload-pathnamest.html")
    (*load-print* variable "Body/v_ld_prs.htm" "v_stload-printst.html")
    (*load-truename* variable "Body/v_ld_pns.htm"
     "v_stload-pathnamest.html")
    (*load-verbose* variable "Body/v_ld_prs.htm" "v_stload-printst.html")
    (*macroexpand-hook* variable "Body/v_mexp_h.htm"
     "v_stmacroexpand-hookst.html")
    (*modules* variable "Body/v_module.htm" "v_stmodulesst.html")
    (*package* variable "Body/v_pkg.htm" "v_stpackagest.html")
    (*print-array* variable "Body/v_pr_ar.htm" "v_stprint-arrayst.html")
    (*print-base* variable "Body/v_pr_bas.htm" "v_stprint-basest.html")
    (*print-case* variable "Body/v_pr_cas.htm" "v_stprint-casest.html")
    (*print-circle* variable "Body/v_pr_cir.htm"
     "v_stprint-circlest.html")
    (*print-escape* variable "Body/v_pr_esc.htm"
     "v_stprint-escapest.html")
    (*print-gensym* variable "Body/v_pr_gen.htm"
     "v_stprint-gensymst.html")
    (*print-length* variable "Body/v_pr_lev.htm" "v_stprint-levelst.html")
    (*print-level* variable "Body/v_pr_lev.htm" "v_stprint-levelst.html")
    (*print-lines* variable "Body/v_pr_lin.htm" "v_stprint-linesst.html")
    (*print-miser-width* variable "Body/v_pr_mis.htm"
     "v_stprint-miser-widthst.html")
    (*print-pprint-dispatch* variable "Body/v_pr_ppr.htm"
     "v_stprint-pprint-dispatchst.html")
    (*print-pretty* variable "Body/v_pr_pre.htm"
     "v_stprint-prettyst.html")
    (*print-radix* variable "Body/v_pr_bas.htm" "v_stprint-basest.html")
    (*print-readably* variable "Body/v_pr_rda.htm"
     "v_stprint-readablyst.html")
    (*print-right-margin* variable "Body/v_pr_rig.htm"
     "v_stprint-right-marginst.html")
    (*query-io* variable "Body/v_debug_.htm" "v_stdebug-iost.html")
    (*random-state* variable "Body/v_rnd_st.htm"
     "v_strandom-statest.html")
    (*read-base* variable "Body/v_rd_bas.htm" "v_stread-basest.html")
    (*read-default-float-format* variable "Body/v_rd_def.htm"
     "v_stread-default-float-formatst.html")
    (*read-eval* variable "Body/v_rd_eva.htm" "v_stread-evalst.html")
    (*read-suppress* variable "Body/v_rd_sup.htm"
     "v_stread-suppressst.html")
    (*readtable* variable "Body/v_rdtabl.htm" "v_streadtablest.html")
    (*standard-input* variable "Body/v_debug_.htm" "v_stdebug-iost.html")
    (*standard-output* variable "Body/v_debug_.htm" "v_stdebug-iost.html")
    (*terminal-io* variable "Body/v_termin.htm" "v_stterminal-iost.html")
    (*trace-output* variable "Body/v_debug_.htm" "v_stdebug-iost.html")
    (+ function "Body/f_pl.htm" "f_pl.html")
    (+ variable "Body/v_pl_plp.htm" "v_pl.html")
    (++ variable "Body/v_pl_plp.htm" "v_pl.html")
    (+++ variable "Body/v_pl_plp.htm" "v_pl.html")
    (- function "Body/f__.htm" "f_-.html")
    (- variable "Body/v__.htm" "v_-.html")
    (/ function "Body/f_sl.htm" "f_sl.html")
    (/ variable "Body/v_sl_sls.htm" "v_sl.html")
    (// variable "Body/v_sl_sls.htm" "v_sl.html")
    (/// variable "Body/v_sl_sls.htm" "v_sl.html")
    (/= function "Body/f_eq_sle.htm" "f_eq_2.html")
    (1+ function "Body/f_1pl_1_.htm" "f_1pl.html")
    (1- function "Body/f_1pl_1_.htm" "f_1pl.html")
    (< function "Body/f_eq_sle.htm" "f_eq_2.html")
    (<= function "Body/f_eq_sle.htm" "f_eq_2.html")
    (= function "Body/f_eq_sle.htm" "f_eq_2.html")
    (> function "Body/f_eq_sle.htm" "f_eq_2.html")
    (>= function "Body/f_eq_sle.htm" "f_eq_2.html")
    (abort function "Body/f_abortc.htm" "f_abort.html")
    (abort restart "Body/r_abort.htm" "r_abort.html")
    (abs function "Body/f_abs.htm" "f_abs.html")
    (acons function "Body/f_acons.htm" "f_acons.html")
    (acos function "Body/f_asin_.htm" "f_asin.html")
    (acosh function "Body/f_sinh_.htm" "f_sinh.html")
    (add-method generic-function "Body/f_add_me.htm" "f_add-method.html")
    (adjoin function "Body/f_adjoin.htm" "f_adjoin.html")
    (adjust-array function "Body/f_adjust.htm" "f_adjust-array.html")
    (adjustable-array-p function "Body/f_adju_1.htm"
     "f_adjustable-array-p.html")
    (allocate-instance generic-function "Body/f_alloca.htm"
     "f_allocate-instance.html")
    (alpha-char-p function "Body/f_alpha_.htm" "f_alpha-char-p.html")
    (alphanumericp function "Body/f_alphan.htm" "f_alphanumericp.html")
    (and macro "Body/m_and.htm" "m_and.html")
    (and type "Body/t_and.htm" "t_and.html")
    (append function "Body/f_append.htm" "f_append.html")
    (apply function "Body/f_apply.htm" "f_apply.html")
    (apropos function "Body/f_apropo.htm" "f_apropos.html")
    (apropos-list function "Body/f_apropo.htm" "f_apropos.html")
    (aref function "Body/f_aref.htm" "f_aref.html")
    (arithmetic-error condition "Body/e_arithm.htm"
     "t_arithmetic-error.html")
    (arithmetic-error-operands function "Body/f_arithm.htm"
     "f_arithmetic-error-operands.html")
    (arithmetic-error-operation function "Body/f_arithm.htm"
     "f_arithmetic-error-operands.html")
    (array class "Body/t_array.htm" "t_array.html")
    (array-dimension function "Body/f_ar_dim.htm"
     "f_array-dimension.html")
    (array-dimension-limit constant "Body/v_ar_dim.htm"
     "v_array-dimension-limit.html")
    (array-dimensions function "Body/f_ar_d_1.htm"
     "f_array-dimensions.html")
    (array-displacement function "Body/f_ar_dis.htm"
     "f_array-displacement.html")
    (array-element-type function "Body/f_ar_ele.htm"
     "f_array-element-type.html")
    (array-has-fill-pointer-p function "Body/f_ar_has.htm"
     "f_array-has-fill-pointer-p.html")
    (array-in-bounds-p function "Body/f_ar_in_.htm"
     "f_array-in-bounds-p.html")
    (array-rank function "Body/f_ar_ran.htm" "f_array-rank.html")
    (array-rank-limit constant "Body/v_ar_ran.htm"
     "v_array-rank-limit.html")
    (array-row-major-index function "Body/f_ar_row.htm"
     "f_array-row-major-index.html")
    (array-total-size function "Body/f_ar_tot.htm"
     "f_array-total-size.html")
    (array-total-size-limit constant "Body/v_ar_tot.htm"
     "v_array-total-size-limit.html")
    (arrayp function "Body/f_arrayp.htm" "f_arrayp.html")
    (ash function "Body/f_ash.htm" "f_ash.html")
    (asin function "Body/f_asin_.htm" "f_asin.html")
    (asinh function "Body/f_sinh_.htm" "f_sinh.html")
    (assert macro "Body/m_assert.htm" "m_assert.html")
    (assoc function "Body/f_assocc.htm" "f_assoc.html")
    (assoc-if function "Body/f_assocc.htm" "f_assoc.html")
    (assoc-if-not function "Body/f_assocc.htm" "f_assoc.html")
    (atan function "Body/f_asin_.htm" "f_asin.html")
    (atanh function "Body/f_sinh_.htm" "f_sinh.html")
    (atom function "Body/f_atom.htm" "f_atom.html")
    (atom type "Body/t_atom.htm" "t_atom.html")
    (base-char type "Body/t_base_c.htm" "t_base-char.html")
    (base-string type "Body/t_base_s.htm" "t_base-string.html")
    (bignum type "Body/t_bignum.htm" "t_bignum.html")
    (bit function "Body/f_bt_sb.htm" "f_bit.html")
    (bit type "Body/t_bit.htm" "t_bit.html")
    (bit-and function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-andc1 function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-andc2 function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-eqv function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-ior function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-nand function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-nor function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-not function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-orc1 function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-orc2 function "Body/f_bt_and.htm" "f_bit-and.html")
    (bit-vector class "Body/t_bt_vec.htm" "t_bit-vector.html")
    (bit-vector-p function "Body/f_bt_vec.htm" "f_bit-vector-p.html")
    (bit-xor function "Body/f_bt_and.htm" "f_bit-and.html")
    (block operator "Body/s_block.htm" "s_block.html")
    (boole function "Body/f_boole.htm" "f_boole.html")
    (boole-1 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-2 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-and constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-andc1 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-andc2 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-c1 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-c2 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-clr constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-eqv constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-ior constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-nand constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-nor constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-orc1 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-orc2 constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-set constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boole-xor constant "Body/v_b_1_b.htm" "v_boole-1.html")
    (boolean type "Body/t_ban.htm" "t_boolean.html")
    (both-case-p function "Body/f_upper_.htm" "f_upper-case-p.html")
    (boundp function "Body/f_boundp.htm" "f_boundp.html")
    (break function "Body/f_break.htm" "f_break.html")
    (broadcast-stream class "Body/t_broadc.htm" "t_broadcast-stream.html")
    (broadcast-stream-streams function "Body/f_broadc.htm"
     "f_broadcast-stream-streams.html")
    (built-in-class class "Body/t_built_.htm" "t_built-in-class.html")
    (butlast function "Body/f_butlas.htm" "f_butlast.html")
    (byte function "Body/f_by_by.htm" "f_byte.html")
    (byte-position function "Body/f_by_by.htm" "f_byte.html")
    (byte-size function "Body/f_by_by.htm" "f_byte.html")
    (caaaar function "Body/f_car_c.htm" "f_car.html")
    (caaadr function "Body/f_car_c.htm" "f_car.html")
    (caaar function "Body/f_car_c.htm" "f_car.html")
    (caadar function "Body/f_car_c.htm" "f_car.html")
    (caaddr function "Body/f_car_c.htm" "f_car.html")
    (caadr function "Body/f_car_c.htm" "f_car.html")
    (caar function "Body/f_car_c.htm" "f_car.html")
    (cadaar function "Body/f_car_c.htm" "f_car.html")
    (cadadr function "Body/f_car_c.htm" "f_car.html")
    (cadar function "Body/f_car_c.htm" "f_car.html")
    (caddar function "Body/f_car_c.htm" "f_car.html")
    (cadddr function "Body/f_car_c.htm" "f_car.html")
    (caddr function "Body/f_car_c.htm" "f_car.html")
    (cadr function "Body/f_car_c.htm" "f_car.html")
    (call-arguments-limit constant "Body/v_call_a.htm"
     "v_call-arguments-limit.html")
    (call-method macro "Body/m_call_m.htm" "m_call-method.html")
    (call-next-method (go (defmethod macro)) "Body/f_call_n.htm"
     "f_call-next-method.html")
    (car function "Body/f_car_c.htm" "f_car.html")
    (case macro "Body/m_case_.htm" "m_case.html")
    (catch operator "Body/s_catch.htm" "s_catch.html")
    (ccase macro "Body/m_case_.htm" "m_case.html")
    (cdaaar function "Body/f_car_c.htm" "f_car.html")
    (cdaadr function "Body/f_car_c.htm" "f_car.html")
    (cdaar function "Body/f_car_c.htm" "f_car.html")
    (cdadar function "Body/f_car_c.htm" "f_car.html")
    (cdaddr function "Body/f_car_c.htm" "f_car.html")
    (cdadr function "Body/f_car_c.htm" "f_car.html")
    (cdar function "Body/f_car_c.htm" "f_car.html")
    (cddaar function "Body/f_car_c.htm" "f_car.html")
    (cddadr function "Body/f_car_c.htm" "f_car.html")
    (cddar function "Body/f_car_c.htm" "f_car.html")
    (cdddar function "Body/f_car_c.htm" "f_car.html")
    (cddddr function "Body/f_car_c.htm" "f_car.html")
    (cdddr function "Body/f_car_c.htm" "f_car.html")
    (cddr function "Body/f_car_c.htm" "f_car.html")
    (cdr function "Body/f_car_c.htm" "f_car.html")
    (ceiling function "Body/f_floorc.htm" "f_floor.html")
    (cell-error condition "Body/e_cell_e.htm" "t_cell-error.html")
    (cell-error-name function "Body/f_cell_e.htm"
     "f_cell-error-name.html")
    (cerror function "Body/f_cerror.htm" "f_cerror.html")
    (change-class generic-function "Body/f_chg_cl.htm"
     "f_change-class.html")
    (char function "Body/f_char_.htm" "f_char.html")
    (char-code function "Body/f_char_c.htm" "f_char-code.html")
    (char-code-limit constant "Body/v_char_c.htm"
     "v_char-code-limit.html")
    (char-downcase function "Body/f_char_u.htm" "f_char-upcase.html")
    (char-equal function "Body/f_chareq.htm" "f_chareq.html")
    (char-greaterp function "Body/f_chareq.htm" "f_chareq.html")
    (char-int function "Body/f_char_i.htm" "f_char-int.html")
    (char-lessp function "Body/f_chareq.htm" "f_chareq.html")
    (char-name function "Body/f_char_n.htm" "f_char-name.html")
    (char-not-equal function "Body/f_chareq.htm" "f_chareq.html")
    (char-not-greaterp function "Body/f_chareq.htm" "f_chareq.html")
    (char-not-lessp function "Body/f_chareq.htm" "f_chareq.html")
    (char-upcase function "Body/f_char_u.htm" "f_char-upcase.html")
    (char/= function "Body/f_chareq.htm" "f_chareq.html")
    (char< function "Body/f_chareq.htm" "f_chareq.html")
    (char<= function "Body/f_chareq.htm" "f_chareq.html")
    (char= function "Body/f_chareq.htm" "f_chareq.html")
    (char> function "Body/f_chareq.htm" "f_chareq.html")
    (char>= function "Body/f_chareq.htm" "f_chareq.html")
    (character function "Body/f_ch.htm" "f_character.html")
    (character class "Body/t_ch.htm" "t_character.html")
    (characterp function "Body/f_chp.htm" "f_characterp.html")
    (check-type macro "Body/m_check_.htm" "m_check-type.html")
    (cis function "Body/f_cis.htm" "f_cis.html")
    (class class "Body/t_class.htm" "t_class.html")
    ;; FIXME: Because CLASS-NAME doesn't have a disambiguation page,
    ;; if we let this definition in, [DOCUMENTATION][clhs] would only
    ;; look specific, but it would be ambiguous.
    #+nil
    (class-name setf-generic-function "Body/f_opsetf.htm"
     "f_setf_class-name.html")
    (class-name generic-function "Body/f_class_.htm" "f_class-name.html")
    (class-of function "Body/f_clas_1.htm" "f_class-of.html")
    (clear-input function "Body/f_clear_.htm" "f_clear-input.html")
    (clear-output function "Body/f_finish.htm" "f_finish-output.html")
    (close function "Body/f_close.htm" "f_close.html")
    (clrhash function "Body/f_clrhas.htm" "f_clrhash.html")
    (code-char function "Body/f_code_c.htm" "f_code-char.html")
    (coerce function "Body/f_coerce.htm" "f_coerce.html")
    (compilation-speed declaration "Body/d_optimi.htm" "d_optimize.html")
    (compile function "Body/f_cmp.htm" "f_compile.html")
    (compile-file function "Body/f_cmp_fi.htm" "f_compile-file.html")
    (compile-file-pathname function "Body/f_cmp__1.htm"
     "f_compile-file-pathname.html")
    (compiled-function type "Body/t_cmpd_f.htm"
     "t_compiled-function.html")
    (compiled-function-p function "Body/f_cmpd_f.htm"
     "f_compiled-function-p.html")
    (compiler-macro-function function "Body/f_cmp_ma.htm"
     "f_compiler-macro-function.html")
    (complement function "Body/f_comple.htm" "f_complement.html")
    (complex function "Body/f_comp_2.htm" "f_complex.html")
    (complex class "Body/t_comple.htm" "t_complex.html")
    (complexp function "Body/f_comp_3.htm" "f_complexp.html")
    (compute-applicable-methods generic-function "Body/f_comput.htm"
     "f_compute-applicable-methods.html")
    (compute-restarts function "Body/f_comp_1.htm"
     "f_compute-restarts.html")
    (concatenate function "Body/f_concat.htm" "f_concatenate.html")
    (concatenated-stream class "Body/t_concat.htm"
     "t_concatenated-stream.html")
    (concatenated-stream-streams function "Body/f_conc_1.htm"
     "f_concatenated-stream-streams.html")
    (cond macro "Body/m_cond.htm" "m_cond.html")
    (condition condition "Body/e_cnd.htm" "t_condition.html")
    (conjugate function "Body/f_conjug.htm" "f_conjugate.html")
    (cons function "Body/f_cons.htm" "f_cons.html")
    (cons class "Body/t_cons.htm" "t_cons.html")
    (consp function "Body/f_consp.htm" "f_consp.html")
    (constantly function "Body/f_cons_1.htm" "f_constantly.html")
    (constantp function "Body/f_consta.htm" "f_constantp.html")
    (continue function "Body/f_abortc.htm" "f_abort.html")
    (continue restart "Body/r_contin.htm" "r_continue.html")
    (control-error condition "Body/e_contro.htm" "t_control-error.html")
    (copy-alist function "Body/f_cp_ali.htm" "f_copy-alist.html")
    (copy-list function "Body/f_cp_lis.htm" "f_copy-list.html")
    (copy-pprint-dispatch function "Body/f_cp_ppr.htm"
     "f_copy-pprint-dispatch.html")
    (copy-readtable function "Body/f_cp_rdt.htm" "f_copy-readtable.html")
    (copy-seq function "Body/f_cp_seq.htm" "f_copy-seq.html")
    (copy-structure function "Body/f_cp_stu.htm" "f_copy-structure.html")
    (copy-symbol function "Body/f_cp_sym.htm" "f_copy-symbol.html")
    (copy-tree function "Body/f_cp_tre.htm" "f_copy-tree.html")
    (cos function "Body/f_sin_c.htm" "f_sin.html")
    (cosh function "Body/f_sinh_.htm" "f_sinh.html")
    (count function "Body/f_countc.htm" "f_count.html")
    (count-if function "Body/f_countc.htm" "f_count.html")
    (count-if-not function "Body/f_countc.htm" "f_count.html")
    (ctypecase macro "Body/m_tpcase.htm" "m_typecase.html")
    (debug declaration "Body/d_optimi.htm" "d_optimize.html")
    (decf macro "Body/m_incf_.htm" "m_incf.html")
    (declaim macro
     "Body/m_declai.htm"
     "m_declaim.html")
    (declaration declaration "Body/d_declar.htm" "d_declaration.html")
    (declare operator
     "Body/s_declar.htm"
     "a_declare.html")
    (decode-float function "Body/f_dec_fl.htm" "f_decode-float.html")
    (decode-universal-time function "Body/f_dec_un.htm"
     "f_decode-universal-time.html")
    (defclass macro "Body/m_defcla.htm" "m_defclass.html")
    (defconstant macro "Body/m_defcon.htm" "m_defconstant.html")
    (defgeneric macro
      "Body/m_defgen.htm"
      "m_defgeneric.html")
    (define-compiler-macro macro
      "Body/m_define.htm"
      "m_define-compiler-macro.html")
    (define-condition macro
        "Body/m_defi_5.htm"
      "m_define-condition.html")
    (define-method-combination macro
     "Body/m_defi_4.htm"
     "m_define-method-combination.html")
    (define-modify-macro macro "Body/m_defi_2.htm"
      "m_define-modify-macro.html")
    (define-setf-expander macro "Body/m_defi_3.htm"
      "m_define-setf-expander.html")
    (define-symbol-macro macro "Body/m_defi_1.htm"
     "m_define-symbol-macro.html")
    (defmacro macro "Body/m_defmac.htm" "m_defmacro.html")
    (defmethod macro "Body/m_defmet.htm" "m_defmethod.html")
    (defpackage macro
      "Body/m_defpkg.htm"
      "m_defpackage.html")
    (defparameter macro "Body/m_defpar.htm" "m_defparameter.html")
    (defsetf macro "Body/m_defset.htm" "m_defsetf.html")
    (defstruct macro "Body/m_defstr.htm" "m_defstruct.html")
    (deftype macro "Body/m_deftp.htm" "m_deftype.html")
    (defun macro "Body/m_defun.htm" "m_defun.html")
    (defvar macro "Body/m_defpar.htm" "m_defparameter.html")
    (delete function "Body/f_rm_rm.htm" "f_remove.html")
    (delete-duplicates function "Body/f_rm_dup.htm"
     "f_remove-duplicates.html")
    (delete-file function "Body/f_del_fi.htm" "f_delete-file.html")
    (delete-if function "Body/f_rm_rm.htm" "f_remove.html")
    (delete-if-not function "Body/f_rm_rm.htm" "f_remove.html")
    (delete-package function "Body/f_del_pk.htm" "f_delete-package.html")
    (denominator function "Body/f_numera.htm" "f_numerator.html")
    (deposit-field function "Body/f_deposi.htm" "f_deposit-field.html")
    (describe function "Body/f_descri.htm" "f_describe.html")
    (describe-object generic-function "Body/f_desc_1.htm"
     "f_describe-object.html")
    (destructuring-bind
      macro
      "Body/m_destru.htm"
      "m_destructuring-bind.html")
    (digit-char function "Body/f_digit_.htm" "f_digit-char.html")
    (digit-char-p function "Body/f_digi_1.htm" "f_digit-char-p.html")
    (directory function "Body/f_dir.htm" "f_directory.html")
    (directory-namestring function "Body/f_namest.htm"
     "f_namestring.html")
    (disassemble function "Body/f_disass.htm" "f_disassemble.html")
    (division-by-zero condition "Body/e_divisi.htm"
     "t_division-by-zero.html")
    (do macro "Body/m_do_do.htm" "m_do.html")
    (do* macro "Body/m_do_do.htm" "m_do.html")
    (do-all-symbols macro "Body/m_do_sym.htm" "m_do-symbols.html")
    (do-external-symbols macro "Body/m_do_sym.htm" "m_do-symbols.html")
    (do-symbols macro "Body/m_do_sym.htm" "m_do-symbols.html")
    (documentation generic-function "Body/f_docume.htm"
     "f_documentation.html")
    #+nil
    (documentation setf-generic-function "Body/f_docume.htm"
     "f_documentation.html")
    (dolist macro "Body/m_dolist.htm" "m_dolist.html")
    (dotimes macro "Body/m_dotime.htm" "m_dotimes.html")
    (double-float type "Body/t_short_.htm" "t_short-float.html")
    (double-float-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (double-float-negative-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (dpb function "Body/f_dpb.htm" "f_dpb.html")
    (dribble function "Body/f_dribbl.htm" "f_dribble.html")
    (dynamic-extent declaration "Body/d_dynami.htm"
     "d_dynamic-extent.html")
    (ecase macro "Body/m_case_.htm" "m_case.html")
    (echo-stream class "Body/t_echo_s.htm" "t_echo-stream.html")
    (echo-stream-input-stream function "Body/f_echo_s.htm"
     "f_echo-stream-input-stream.html")
    (echo-stream-output-stream function "Body/f_echo_s.htm"
     "f_echo-stream-input-stream.html")
    (ed function "Body/f_ed.htm" "f_ed.html")
    (eighth function "Body/f_firstc.htm" "f_first.html")
    (elt function "Body/f_elt.htm" "f_elt.html")
    (encode-universal-time function "Body/f_encode.htm"
     "f_encode-universal-time.html")
    (end-of-file condition "Body/e_end_of.htm" "t_end-of-file.html")
    (endp function "Body/f_endp.htm" "f_endp.html")
    (enough-namestring function "Body/f_namest.htm" "f_namestring.html")
    (ensure-directories-exist function "Body/f_ensu_1.htm"
     "f_ensure-directories-exist.html")
    (ensure-generic-function function "Body/f_ensure.htm"
     "f_ensure-generic-function.html")
    (eq function "Body/f_eq.htm" "f_eq.html")
    (eql function "Body/f_eql.htm" "f_eql.html")
    (eql type "Body/t_eql.htm" "t_eql.html")
    (equal function "Body/f_equal.htm" "f_equal.html")
    (equalp function "Body/f_equalp.htm" "f_equalp.html")
    (error condition "Body/e_error.htm" "t_error.html")
    (error function "Body/f_error.htm" "f_error.html")
    (etypecase macro "Body/m_tpcase.htm" "m_typecase.html")
    (eval function "Body/f_eval.htm" "f_eval.html")
    (eval-when operator "Body/s_eval_w.htm" "s_eval-when.html")
    (evenp function "Body/f_evenpc.htm" "f_evenp.html")
    (every function "Body/f_everyc.htm" "f_every.html")
    (exp function "Body/f_exp_e.htm" "f_exp.html")
    (export function "Body/f_export.htm" "f_export.html")
    (expt function "Body/f_exp_e.htm" "f_exp.html")
    (extended-char type "Body/t_extend.htm" "t_extended-char.html")
    (fboundp function "Body/f_fbound.htm" "f_fboundp.html")
    (fceiling function "Body/f_floorc.htm" "f_floor.html")
    (fdefinition function "Body/f_fdefin.htm" "f_fdefinition.html")
    (ffloor function "Body/f_floorc.htm" "f_floor.html")
    (fifth function "Body/f_firstc.htm" "f_first.html")
    (file-author function "Body/f_file_a.htm" "f_file-author.html")
    (file-error condition "Body/e_file_e.htm" "t_file-error.html")
    (file-error-pathname function "Body/f_file_e.htm"
     "f_file-error-pathname.html")
    (file-length function "Body/f_file_l.htm" "f_file-length.html")
    (file-namestring function "Body/f_namest.htm" "f_namestring.html")
    (file-position function "Body/f_file_p.htm" "f_file-position.html")
    (file-stream class "Body/t_file_s.htm" "t_file-stream.html")
    (file-string-length function "Body/f_file_s.htm"
     "f_file-string-length.html")
    (file-write-date function "Body/f_file_w.htm"
     "f_file-write-date.html")
    (fill function "Body/f_fill.htm" "f_fill.html")
    (fill-pointer function "Body/f_fill_p.htm" "f_fill-pointer.html")
    (find function "Body/f_find_.htm" "f_find.html")
    (find-all-symbols function "Body/f_find_a.htm"
     "f_find-all-symbols.html")
    (find-class function "Body/f_find_c.htm" "f_find-class.html")
    (find-if function "Body/f_find_.htm" "f_find.html")
    (find-if-not function "Body/f_find_.htm" "f_find.html")
    (find-method generic-function "Body/f_find_m.htm"
     "f_find-method.html")
    (find-package function "Body/f_find_p.htm" "f_find-package.html")
    (find-restart function "Body/f_find_r.htm" "f_find-restart.html")
    (find-symbol function "Body/f_find_s.htm" "f_find-symbol.html")
    (finish-output function "Body/f_finish.htm" "f_finish-output.html")
    (first function "Body/f_firstc.htm" "f_first.html")
    (fixnum type "Body/t_fixnum.htm" "t_fixnum.html")
    (flet operator
      "Body/s_flet_.htm"
      "s_flet.html")
    (float function "Body/f_float.htm" "f_float.html")
    (float class "Body/t_float.htm" "t_float.html")
    (float-digits function "Body/f_dec_fl.htm" "f_decode-float.html")
    (float-precision function "Body/f_dec_fl.htm" "f_decode-float.html")
    (float-radix function "Body/f_dec_fl.htm" "f_decode-float.html")
    (float-sign function "Body/f_dec_fl.htm" "f_decode-float.html")
    (floating-point-inexact condition "Body/e_floa_1.htm"
     "t_floating-point-inexact.html")
    (floating-point-invalid-operation condition "Body/e_floati.htm"
     "t_floating-point-invalid-operation.html")
    (floating-point-overflow condition "Body/e_floa_2.htm"
     "t_floating-point-overflow.html")
    (floating-point-underflow condition "Body/e_floa_3.htm"
     "t_floating-point-underflow.html")
    (floatp function "Body/f_floatp.htm" "f_floatp.html")
    (floor function "Body/f_floorc.htm" "f_floor.html")
    (fmakunbound function "Body/f_fmakun.htm" "f_fmakunbound.html")
    (force-output function "Body/f_finish.htm" "f_finish-output.html")
    (format function "Body/f_format.htm" "f_format.html")
    (formatter macro "Body/m_format.htm" "m_formatter.html")
    (fourth function "Body/f_firstc.htm" "f_first.html")
    (fresh-line function "Body/f_terpri.htm" "f_terpri.html")
    (fround function "Body/f_floorc.htm" "f_floor.html")
    (ftruncate function "Body/f_floorc.htm" "f_floor.html")
    (ftype declaration "Body/d_ftype.htm" "d_ftype.html")
    (funcall function "Body/f_funcal.htm" "f_funcall.html")
    (function operator "Body/s_fn.htm" "s_function.html")
    (function class "Body/t_fn.htm" "t_function.html")
    (function-keywords generic-function "Body/f_fn_kwd.htm"
     "f_function-keywords.html")
    (function-lambda-expression function "Body/f_fn_lam.htm"
     "f_function-lambda-expression.html")
    (functionp function "Body/f_fnp.htm" "f_functionp.html")
    (gcd function "Body/f_gcd.htm" "f_gcd.html")
    (generic-function class "Body/t_generi.htm" "t_generic-function.html")
    (gensym function "Body/f_gensym.htm" "f_gensym.html")
    (gentemp function "Body/f_gentem.htm" "f_gentemp.html")
    (get function "Body/f_get.htm" "f_get.html")
    (get-decoded-time function "Body/f_get_un.htm"
     "f_get-universal-time.html")
    (get-dispatch-macro-character function "Body/f_set__1.htm"
     "f_set-dispatch-macro-character.html")
    (get-internal-real-time function "Body/f_get_in.htm"
     "f_get-internal-real-time.html")
    (get-internal-run-time function "Body/f_get__1.htm"
     "f_get-internal-run-time.html")
    (get-macro-character function "Body/f_set_ma.htm"
     "f_set-macro-character.html")
    (get-output-stream-string function "Body/f_get_ou.htm"
     "f_get-output-stream-string.html")
    (get-properties function "Body/f_get_pr.htm" "f_get-properties.html")
    (get-setf-expansion function "Body/f_get_se.htm"
     "f_get-setf-expansion.html")
    (get-universal-time function "Body/f_get_un.htm"
     "f_get-universal-time.html")
    (getf function "Body/f_getf.htm" "f_getf.html")
    (gethash function "Body/f_gethas.htm" "f_gethash.html")
    (go operator "Body/s_go.htm" "s_go.html")
    (graphic-char-p function "Body/f_graphi.htm" "f_graphic-char-p.html")
    (handler-bind macro
      "Body/m_handle.htm"
      "m_handler-bind.html")
    (handler-case macro "Body/m_hand_1.htm" "m_handler-case.html")
    (hash-table class "Body/t_hash_t.htm" "t_hash-table.html")
    (hash-table-count function "Body/f_hash_1.htm"
     "f_hash-table-count.html")
    (hash-table-p function "Body/f_hash_t.htm" "f_hash-table-p.html")
    (hash-table-rehash-size function "Body/f_hash_2.htm"
     "f_hash-table-rehash-size.html")
    (hash-table-rehash-threshold function "Body/f_hash_3.htm"
     "f_hash-table-rehash-threshold.html")
    (hash-table-size function "Body/f_hash_4.htm"
     "f_hash-table-size.html")
    (hash-table-test function "Body/f_hash_5.htm"
     "f_hash-table-test.html")
    (host-namestring function "Body/f_namest.htm" "f_namestring.html")
    (identity function "Body/f_identi.htm" "f_identity.html")
    (if operator
        "Body/s_if.htm"
        "s_if.html")
    (ignorable declaration "Body/d_ignore.htm" "d_ignore.html")
    (ignore declaration "Body/d_ignore.htm" "d_ignore.html")
    (ignore-errors macro "Body/m_ignore.htm" "m_ignore-errors.html")
    (imagpart function "Body/f_realpa.htm" "f_realpart.html")
    (import function "Body/f_import.htm" "f_import.html")
    ;; Defeat SLIME's in-package parser.
    (#.'in-package macro "Body/m_in_pkg.htm" "m_in-package.html")
    (incf macro "Body/m_incf_.htm" "m_incf.html")
    (initialize-instance generic-function "Body/f_init_i.htm"
     "f_initialize-instance.html")
    (inline declaration "Body/d_inline.htm" "d_inline.html")
    (input-stream-p function "Body/f_in_stm.htm" "f_input-stream-p.html")
    (inspect function "Body/f_inspec.htm" "f_inspect.html")
    (integer class "Body/t_intege.htm" "t_integer.html")
    (integer-decode-float function "Body/f_dec_fl.htm"
     "f_decode-float.html")
    (integer-length function "Body/f_intege.htm" "f_integer-length.html")
    (integerp function "Body/f_inte_1.htm" "f_integerp.html")
    (interactive-stream-p function "Body/f_intera.htm"
     "f_interactive-stream-p.html")
    (intern function "Body/f_intern.htm" "f_intern.html")
    (internal-time-units-per-second constant "Body/v_intern.htm"
     "v_internal-time-units-per-second.html")
    (intersection function "Body/f_isec_.htm" "f_intersection.html")
    (invalid-method-error function "Body/f_invali.htm"
     "f_invalid-method-error.html")
    (invoke-debugger function "Body/f_invoke.htm"
     "f_invoke-debugger.html")
    (invoke-restart function "Body/f_invo_1.htm" "f_invoke-restart.html")
    (invoke-restart-interactively function "Body/f_invo_2.htm"
     "f_invoke-restart-interactively.html")
    (isqrt function "Body/f_sqrt_.htm" "f_sqrt.html")
    (keyword type "Body/t_kwd.htm" "t_keyword.html")
    (keywordp function "Body/f_kwdp.htm" "f_keywordp.html")
    (labels operator
      "Body/s_flet_.htm"
      "s_flet.html")
    (lambda macro "Body/m_lambda.htm" "m_lambda.html")
    ;; KLUDGE: The spec lists LAMBDA as a symbol. As with the
    ;; DOCUMENTATION "symbols", this is misguided, as it does not
    ;; identify the context. We also add a fake section later. This
    ;; entry makes (DEFINITIONS LAMBDA :DTYPE 'TOP) know about this
    ;; hack (and consequently completion for C-.).
    (lambda (go ("Lambda Symbol" (clhs section)))
      "Body/s_lambda.htm" "a_lambda.html")
    (lambda-list-keywords constant "Body/v_lambda.htm"
     "v_lambda-list-keywords.html")
    (lambda-parameters-limit constant "Body/v_lamb_1.htm"
     "v_lambda-parameters-limit.html")
    (last function "Body/f_last.htm" "f_last.html")
    (lcm function "Body/f_lcm.htm" "f_lcm.html")
    (ldb function "Body/f_ldb.htm" "f_ldb.html")
    (ldb-test function "Body/f_ldb_te.htm" "f_ldb-test.html")
    (ldiff function "Body/f_ldiffc.htm" "f_ldiff.html")
    (least-negative-double-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-negative-long-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-negative-normalized-double-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-negative-normalized-long-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-negative-normalized-short-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-negative-normalized-single-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-negative-short-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-negative-single-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-double-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-long-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-normalized-double-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-normalized-long-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-normalized-short-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-normalized-single-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-short-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (least-positive-single-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (length function "Body/f_length.htm" "f_length.html")
    (let operator
      "Body/s_let_l.htm"
      "s_let.html")
    (let* operator
      "Body/s_let_l.htm"
      "s_let.html")
    (lisp-implementation-type function "Body/f_lisp_i.htm"
     "f_lisp-implementation-type.html")
    (lisp-implementation-version function "Body/f_lisp_i.htm"
     "f_lisp-implementation-type.html")
    (list function "Body/f_list_.htm" "f_list.html")
    (list class "Body/t_list.htm" "t_list.html")
    (list* function "Body/f_list_.htm" "f_list.html")
    (list-all-packages function "Body/f_list_a.htm"
     "f_list-all-packages.html")
    (list-length function "Body/f_list_l.htm" "f_list-length.html")
    (listen function "Body/f_listen.htm" "f_listen.html")
    (listp function "Body/f_listp.htm" "f_listp.html")
    (load function "Body/f_load.htm" "f_load.html")
    (load-logical-pathname-translations function "Body/f_ld_log.htm"
     "f_load-logical-pathname-translations.html")
    (load-time-value operator "Body/s_ld_tim.htm"
     "s_load-time-value.html")
    (locally operator "Body/s_locall.htm" "s_locally.html")
    (log function "Body/f_log.htm" "f_log.html")
    (logand function "Body/f_logand.htm" "f_logand.html")
    (logandc1 function "Body/f_logand.htm" "f_logand.html")
    (logandc2 function "Body/f_logand.htm" "f_logand.html")
    (logbitp function "Body/f_logbtp.htm" "f_logbitp.html")
    (logcount function "Body/f_logcou.htm" "f_logcount.html")
    (logeqv function "Body/f_logand.htm" "f_logand.html")
    (logical-pathname function "Body/f_logi_1.htm"
     "f_logical-pathname.html")
    (logical-pathname class "Body/t_logica.htm" "t_logical-pathname.html")
    (logical-pathname-translations function "Body/f_logica.htm"
     "f_logical-pathname-translations.html")
    (logior function "Body/f_logand.htm" "f_logand.html")
    (lognand function "Body/f_logand.htm" "f_logand.html")
    (lognor function "Body/f_logand.htm" "f_logand.html")
    (lognot function "Body/f_logand.htm" "f_logand.html")
    (logorc1 function "Body/f_logand.htm" "f_logand.html")
    (logorc2 function "Body/f_logand.htm" "f_logand.html")
    (logtest function "Body/f_logtes.htm" "f_logtest.html")
    (logxor function "Body/f_logand.htm" "f_logand.html")
    (long-float type "Body/t_short_.htm" "t_short-float.html")
    (long-float-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (long-float-negative-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (long-site-name function "Body/f_short_.htm" "f_short-site-name.html")
    (loop macro "Body/m_loop.htm" "m_loop.html")
    (loop-finish macro "Body/m_loop_f.htm" "m_loop-finish.html")
    (lower-case-p function "Body/f_upper_.htm" "f_upper-case-p.html")
    (machine-instance function "Body/f_mach_i.htm"
     "f_machine-instance.html")
    (machine-type function "Body/f_mach_t.htm" "f_machine-type.html")
    (machine-version function "Body/f_mach_v.htm"
     "f_machine-version.html")
    (macro-function function "Body/f_macro_.htm" "f_macro-function.html")
    (macroexpand function "Body/f_mexp_.htm" "f_macroexpand.html")
    (macroexpand-1 function "Body/f_mexp_.htm" "f_macroexpand.html")
    (macrolet operator
      "Body/s_flet_.htm"
      "s_flet.html")
    (make-array function "Body/f_mk_ar.htm" "f_make-array.html")
    (make-broadcast-stream function "Body/f_mk_bro.htm"
     "f_make-broadcast-stream.html")
    (make-concatenated-stream function "Body/f_mk_con.htm"
     "f_make-concatenated-stream.html")
    (make-condition function "Body/f_mk_cnd.htm" "f_make-condition.html")
    (make-dispatch-macro-character function "Body/f_mk_dis.htm"
     "f_make-dispatch-macro-character.html")
    (make-echo-stream function "Body/f_mk_ech.htm"
     "f_make-echo-stream.html")
    (make-hash-table function "Body/f_mk_has.htm"
     "f_make-hash-table.html")
    (make-instance generic-function "Body/f_mk_ins.htm"
     "f_make-instance.html")
    (make-instances-obsolete generic-function "Body/f_mk_i_1.htm"
     "f_make-instances-obsolete.html")
    (make-list function "Body/f_mk_lis.htm" "f_make-list.html")
    (make-load-form generic-function "Body/f_mk_ld_.htm"
     "f_make-load-form.html")
    (make-load-form-saving-slots function "Body/f_mk_l_1.htm"
     "f_make-load-form-saving-slots.html")
    (make-method macro "Body/m_call_m.htm" "m_call-method.html")
    (make-package function "Body/f_mk_pkg.htm" "f_make-package.html")
    (make-pathname function "Body/f_mk_pn.htm" "f_make-pathname.html")
    (make-random-state function "Body/f_mk_rnd.htm"
     "f_make-random-state.html")
    (make-sequence function "Body/f_mk_seq.htm" "f_make-sequence.html")
    (make-string function "Body/f_mk_stg.htm" "f_make-string.html")
    (make-string-input-stream function "Body/f_mk_s_1.htm"
     "f_make-string-input-stream.html")
    (make-string-output-stream function "Body/f_mk_s_2.htm"
     "f_make-string-output-stream.html")
    (make-symbol function "Body/f_mk_sym.htm" "f_make-symbol.html")
    (make-synonym-stream function "Body/f_mk_syn.htm"
     "f_make-synonym-stream.html")
    (make-two-way-stream function "Body/f_mk_two.htm"
     "f_make-two-way-stream.html")
    (makunbound function "Body/f_makunb.htm" "f_makunbound.html")
    (map function "Body/f_map.htm" "f_map.html")
    (map-into function "Body/f_map_in.htm" "f_map-into.html")
    (mapc function "Body/f_mapc_.htm" "f_mapc.html")
    (mapcan function "Body/f_mapc_.htm" "f_mapc.html")
    (mapcar function "Body/f_mapc_.htm" "f_mapc.html")
    (mapcon function "Body/f_mapc_.htm" "f_mapc.html")
    (maphash function "Body/f_maphas.htm" "f_maphash.html")
    (mapl function "Body/f_mapc_.htm" "f_mapc.html")
    (maplist function "Body/f_mapc_.htm" "f_mapc.html")
    (mask-field function "Body/f_mask_f.htm" "f_mask-field.html")
    (max function "Body/f_max_m.htm" "f_max.html")
    (member function "Body/f_mem_m.htm" "f_member.html")
    (member type "Body/t_member.htm" "t_member.html")
    (member-if function "Body/f_mem_m.htm" "f_member.html")
    (member-if-not function "Body/f_mem_m.htm" "f_member.html")
    (merge function "Body/f_merge.htm" "f_merge.html")
    (merge-pathnames function "Body/f_merge_.htm"
     "f_merge-pathnames.html")
    (method class "Body/t_method.htm" "t_method.html")
    (method-combination class "Body/t_meth_1.htm"
     "t_method-combination.html")
    (method-combination-error function "Body/f_meth_1.htm"
     "f_method-combination-error.html")
    (method-qualifiers generic-function "Body/f_method.htm"
     "f_method-qualifiers.html")
    (min function "Body/f_max_m.htm" "f_max.html")
    (minusp function "Body/f_minusp.htm" "f_minusp.html")
    (mismatch function "Body/f_mismat.htm" "f_mismatch.html")
    (mod function "Body/f_mod_r.htm" "f_mod.html")
    (mod type "Body/t_mod.htm" "t_mod.html")
    (most-negative-double-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (most-negative-fixnum constant "Body/v_most_p.htm"
     "v_most-positive-fixnum.html")
    (most-negative-long-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (most-negative-short-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (most-negative-single-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (most-positive-double-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (most-positive-fixnum constant "Body/v_most_p.htm"
     "v_most-positive-fixnum.html")
    (most-positive-long-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (most-positive-short-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (most-positive-single-float constant "Body/v_most_1.htm"
     "v_most-positive-short-float.html")
    (muffle-warning function "Body/f_abortc.htm" "f_abort.html")
    (muffle-warning restart "Body/r_muffle.htm" "r_muffle-warning.html")
    (multiple-value-bind macro
        "Body/m_multip.htm"
      "m_multiple-value-bind.html")
    (multiple-value-call operator
      "Body/s_multip.htm"
      "s_multiple-value-call.html")
    (multiple-value-list macro "Body/m_mult_1.htm"
     "m_multiple-value-list.html")
    (multiple-value-prog1 operator
      "Body/s_mult_1.htm"
      "s_multiple-value-prog1.html")
    (multiple-value-setq macro
      "Body/m_mult_2.htm"
      "m_multiple-value-setq.html")
    (multiple-values-limit constant "Body/v_multip.htm"
     "v_multiple-values-limit.html")
    (name-char function "Body/f_name_c.htm" "f_name-char.html")
    (namestring function "Body/f_namest.htm" "f_namestring.html")
    (nbutlast function "Body/f_butlas.htm" "f_butlast.html")
    (nconc function "Body/f_nconc.htm" "f_nconc.html")
    (next-method-p (go (defmethod macro)) "Body/f_next_m.htm"
     "f_next-method-p.html")
    (nil constant "Body/v_nil.htm" "v_nil.html")
    (nil type "Body/t_nil.htm" "t_nil.html")
    (nintersection function "Body/f_isec_.htm" "f_intersection.html")
    (ninth function "Body/f_firstc.htm" "f_first.html")
    (no-applicable-method generic-function "Body/f_no_app.htm"
     "f_no-applicable-method.html")
    (no-next-method generic-function "Body/f_no_nex.htm"
     "f_no-next-method.html")
    (not function "Body/f_not.htm" "f_not.html")
    (not type "Body/t_not.htm" "t_not.html")
    (notany function "Body/f_everyc.htm" "f_every.html")
    (notevery function "Body/f_everyc.htm" "f_every.html")
    (notinline declaration "Body/d_inline.htm" "d_inline.html")
    (nreconc function "Body/f_revapp.htm" "f_revappend.html")
    (nreverse function "Body/f_revers.htm" "f_reverse.html")
    (nset-difference function "Body/f_set_di.htm" "f_set-difference.html")
    (nset-exclusive-or function "Body/f_set_ex.htm"
     "f_set-exclusive-or.html")
    (nstring-capitalize function "Body/f_stg_up.htm"
     "f_string-upcase.html")
    (nstring-downcase function "Body/f_stg_up.htm" "f_string-upcase.html")
    (nstring-upcase function "Body/f_stg_up.htm" "f_string-upcase.html")
    (nsublis function "Body/f_sublis.htm" "f_sublis.html")
    (nsubst function "Body/f_substc.htm" "f_subst.html")
    (nsubst-if function "Body/f_substc.htm" "f_subst.html")
    (nsubst-if-not function "Body/f_substc.htm" "f_subst.html")
    (nsubstitute function "Body/f_sbs_s.htm" "f_substitute.html")
    (nsubstitute-if function "Body/f_sbs_s.htm" "f_substitute.html")
    (nsubstitute-if-not function "Body/f_sbs_s.htm" "f_substitute.html")
    (nth function "Body/f_nth.htm" "f_nth.html")
    (nth-value macro "Body/m_nth_va.htm" "m_nth-value.html")
    (nthcdr function "Body/f_nthcdr.htm" "f_nthcdr.html")
    (null function "Body/f_null.htm" "f_null.html")
    (null class "Body/t_null.htm" "t_null.html")
    (number class "Body/t_number.htm" "t_number.html")
    (numberp function "Body/f_nump.htm" "f_numberp.html")
    (numerator function "Body/f_numera.htm" "f_numerator.html")
    (nunion function "Body/f_unionc.htm" "f_union.html")
    (oddp function "Body/f_evenpc.htm" "f_evenp.html")
    (open function "Body/f_open.htm" "f_open.html")
    (open-stream-p function "Body/f_open_s.htm" "f_open-stream-p.html")
    (optimize declaration "Body/d_optimi.htm" "d_optimize.html")
    (or macro "Body/m_or.htm" "m_or.html")
    (or type "Body/t_or.htm" "t_or.html")
    (otherwise (go (case macro)) "Body/m_case_.htm" "m_case.html")
    (output-stream-p function "Body/f_in_stm.htm" "f_input-stream-p.html")
    (package class "Body/t_pkg.htm" "t_package.html")
    (package-error condition "Body/e_pkg_er.htm" "t_package-error.html")
    (package-error-package function "Body/f_pkg_er.htm"
     "f_package-error-package.html")
    (package-name function "Body/f_pkg_na.htm" "f_package-name.html")
    (package-nicknames function "Body/f_pkg_ni.htm"
     "f_package-nicknames.html")
    (package-shadowing-symbols function "Body/f_pkg_sh.htm"
     "f_package-shadowing-symbols.html")
    (package-use-list function "Body/f_pkg_us.htm"
     "f_package-use-list.html")
    (package-used-by-list function "Body/f_pkg__1.htm"
     "f_package-used-by-list.html")
    (packagep function "Body/f_pkgp.htm" "f_packagep.html")
    (pairlis function "Body/f_pairli.htm" "f_pairlis.html")
    (parse-error condition "Body/e_parse_.htm" "t_parse-error.html")
    (parse-integer function "Body/f_parse_.htm" "f_parse-integer.html")
    (parse-namestring function "Body/f_pars_1.htm"
     "f_parse-namestring.html")
    (pathname function "Body/f_pn.htm" "f_pathname.html")
    (pathname class "Body/t_pn.htm" "t_pathname.html")
    (pathname-device function "Body/f_pn_hos.htm" "f_pathname-host.html")
    (pathname-directory function "Body/f_pn_hos.htm"
     "f_pathname-host.html")
    (pathname-host function "Body/f_pn_hos.htm" "f_pathname-host.html")
    (pathname-match-p function "Body/f_pn_mat.htm"
     "f_pathname-match-p.html")
    (pathname-name function "Body/f_pn_hos.htm" "f_pathname-host.html")
    (pathname-type function "Body/f_pn_hos.htm" "f_pathname-host.html")
    (pathname-version function "Body/f_pn_hos.htm" "f_pathname-host.html")
    (pathnamep function "Body/f_pnp.htm" "f_pathnamep.html")
    (peek-char function "Body/f_peek_c.htm" "f_peek-char.html")
    (phase function "Body/f_phase.htm" "f_phase.html")
    (pi constant "Body/v_pi.htm" "v_pi.html")
    (plusp function "Body/f_minusp.htm" "f_minusp.html")
    (pop macro "Body/m_pop.htm" "m_pop.html")
    (position function "Body/f_pos_p.htm" "f_position.html")
    (position-if function "Body/f_pos_p.htm" "f_position.html")
    (position-if-not function "Body/f_pos_p.htm" "f_position.html")
    (pprint function "Body/f_wr_pr.htm" "f_write.html")
    (pprint-dispatch function "Body/f_ppr_di.htm"
     "f_pprint-dispatch.html")
    (pprint-exit-if-list-exhausted macro "Body/m_ppr_ex.htm"
     "m_pprint-exit-if-list-exhausted.html")
    (pprint-fill function "Body/f_ppr_fi.htm" "f_pprint-fill.html")
    (pprint-indent function "Body/f_ppr_in.htm" "f_pprint-indent.html")
    (pprint-linear function "Body/f_ppr_fi.htm" "f_pprint-fill.html")
    (pprint-logical-block macro
      "Body/m_ppr_lo.htm"
      "m_pprint-logical-block.html")
    (pprint-newline function "Body/f_ppr_nl.htm" "f_pprint-newline.html")
    (pprint-pop macro "Body/m_ppr_po.htm" "m_pprint-pop.html")
    (pprint-tab function "Body/f_ppr_ta.htm" "f_pprint-tab.html")
    (pprint-tabular function "Body/f_ppr_fi.htm" "f_pprint-fill.html")
    (prin1 function "Body/f_wr_pr.htm" "f_write.html")
    (prin1-to-string function "Body/f_wr_to_.htm"
     "f_write-to-string.html")
    (princ function "Body/f_wr_pr.htm" "f_write.html")
    (princ-to-string function "Body/f_wr_to_.htm"
     "f_write-to-string.html")
    (print function "Body/f_wr_pr.htm" "f_write.html")
    (print-not-readable condition "Body/e_pr_not.htm"
     "t_print-not-readable.html")
    (print-not-readable-object function "Body/f_pr_not.htm"
     "f_print-not-readable-object.html")
    (print-object generic-function "Body/f_pr_obj.htm"
     "f_print-object.html")
    (print-unreadable-object macro
      "Body/m_pr_unr.htm"
      "m_print-unreadable-object.html")
    (probe-file function "Body/f_probe_.htm" "f_probe-file.html")
    (proclaim function "Body/f_procla.htm" "f_proclaim.html")
    (prog macro "Body/m_prog_.htm" "m_prog.html")
    (prog* macro "Body/m_prog_.htm" "m_prog.html")
    (prog1 macro "Body/m_prog1c.htm" "m_prog1.html")
    (prog2 macro "Body/m_prog1c.htm" "m_prog1.html")
    (progn operator "Body/s_progn.htm" "s_progn.html")
    (program-error condition "Body/e_progra.htm" "t_program-error.html")
    (progv operator "Body/s_progv.htm" "s_progv.html")
    (provide function "Body/f_provid.htm" "f_provide.html")
    (psetf macro "Body/m_setf_.htm"
     "m_setf.html")
    (psetq macro "Body/m_psetq.htm"
     "m_psetq.html")
    (push macro "Body/m_push.htm" "m_push.html")
    (pushnew macro "Body/m_pshnew.htm" "m_pushnew.html")
    (quote operator "Body/s_quote.htm" "s_quote.html")
    (random function "Body/f_random.htm" "f_random.html")
    (random-state class "Body/t_rnd_st.htm" "t_random-state.html")
    (random-state-p function "Body/f_rnd_st.htm" "f_random-state-p.html")
    (rassoc function "Body/f_rassoc.htm" "f_rassoc.html")
    (rassoc-if function "Body/f_rassoc.htm" "f_rassoc.html")
    (rassoc-if-not function "Body/f_rassoc.htm" "f_rassoc.html")
    (ratio class "Body/t_ratio.htm" "t_ratio.html")
    (rational function "Body/f_ration.htm" "f_rational.html")
    (rational class "Body/t_ration.htm" "t_rational.html")
    (rationalize function "Body/f_ration.htm" "f_rational.html")
    (rationalp function "Body/f_rati_1.htm" "f_rationalp.html")
    (read function "Body/f_rd_rd.htm" "f_read.html")
    (read-byte function "Body/f_rd_by.htm" "f_read-byte.html")
    (read-char function "Body/f_rd_cha.htm" "f_read-char.html")
    (read-char-no-hang function "Body/f_rd_c_1.htm"
     "f_read-char-no-hang.html")
    (read-delimited-list function "Body/f_rd_del.htm"
     "f_read-delimited-list.html")
    (read-from-string function "Body/f_rd_fro.htm"
     "f_read-from-string.html")
    (read-line function "Body/f_rd_lin.htm" "f_read-line.html")
    (read-preserving-whitespace function "Body/f_rd_rd.htm" "f_read.html")
    (read-sequence function "Body/f_rd_seq.htm" "f_read-sequence.html")
    (reader-error condition "Body/e_rder_e.htm" "t_reader-error.html")
    (readtable class "Body/t_rdtabl.htm" "t_readtable.html")
    (readtable-case function "Body/f_rdtabl.htm" "f_readtable-case.html")
    (readtablep function "Body/f_rdta_1.htm" "f_readtablep.html")
    (real class "Body/t_real.htm" "t_real.html")
    (realp function "Body/f_realp.htm" "f_realp.html")
    (realpart function "Body/f_realpa.htm" "f_realpart.html")
    (reduce function "Body/f_reduce.htm" "f_reduce.html")
    (reinitialize-instance generic-function "Body/f_reinit.htm"
     "f_reinitialize-instance.html")
    (rem function "Body/f_mod_r.htm" "f_mod.html")
    (remf macro "Body/m_remf.htm" "m_remf.html")
    (remhash function "Body/f_remhas.htm" "f_remhash.html")
    (remove function "Body/f_rm_rm.htm" "f_remove.html")
    (remove-duplicates function "Body/f_rm_dup.htm"
     "f_remove-duplicates.html")
    (remove-if function "Body/f_rm_rm.htm" "f_remove.html")
    (remove-if-not function "Body/f_rm_rm.htm" "f_remove.html")
    (remove-method generic-function "Body/f_rm_met.htm"
     "f_remove-method.html")
    (remprop function "Body/f_rempro.htm" "f_remprop.html")
    (rename-file function "Body/f_rn_fil.htm" "f_rename-file.html")
    (rename-package function "Body/f_rn_pkg.htm" "f_rename-package.html")
    (replace function "Body/f_replac.htm" "f_replace.html")
    (require function "Body/f_provid.htm" "f_provide.html")
    (rest function "Body/f_rest.htm" "f_rest.html")
    (restart class "Body/t_rst.htm" "t_restart.html")
    (restart-bind macro
      "Body/m_rst_bi.htm"
      "m_restart-bind.html")
    (restart-case macro
      "Body/m_rst_ca.htm"
      "m_restart-case.html")
    (restart-name function "Body/f_rst_na.htm" "f_restart-name.html")
    (return macro "Body/m_return.htm" "m_return.html")
    (return-from operator "Body/s_ret_fr.htm" "s_return-from.html")
    (revappend function "Body/f_revapp.htm" "f_revappend.html")
    (reverse function "Body/f_revers.htm" "f_reverse.html")
    (room function "Body/f_room.htm" "f_room.html")
    (rotatef macro "Body/m_rotate.htm" "m_rotatef.html")
    (round function "Body/f_floorc.htm" "f_floor.html")
    (row-major-aref function "Body/f_row_ma.htm" "f_row-major-aref.html")
    (rplaca function "Body/f_rplaca.htm" "f_rplaca.html")
    (rplacd function "Body/f_rplaca.htm" "f_rplaca.html")
    (safety declaration "Body/d_optimi.htm" "d_optimize.html")
    (satisfies type "Body/t_satisf.htm" "t_satisfies.html")
    (sbit function "Body/f_bt_sb.htm" "f_bit.html")
    (scale-float function "Body/f_dec_fl.htm" "f_decode-float.html")
    (schar function "Body/f_char_.htm" "f_char.html")
    (search function "Body/f_search.htm" "f_search.html")
    (second function "Body/f_firstc.htm" "f_first.html")
    (sequence class "Body/t_seq.htm" "t_sequence.html")
    (serious-condition condition "Body/e_seriou.htm"
     "t_serious-condition.html")
    (set function "Body/f_set.htm" "f_set.html")
    (set-difference function "Body/f_set_di.htm" "f_set-difference.html")
    (set-dispatch-macro-character function "Body/f_set__1.htm"
     "f_set-dispatch-macro-character.html")
    (set-exclusive-or function "Body/f_set_ex.htm"
     "f_set-exclusive-or.html")
    (set-macro-character function "Body/f_set_ma.htm"
     "f_set-macro-character.html")
    (set-pprint-dispatch function "Body/f_set_pp.htm"
     "f_set-pprint-dispatch.html")
    (set-syntax-from-char function "Body/f_set_sy.htm"
     "f_set-syntax-from-char.html")
    (setf macro "Body/m_setf_.htm"
     "m_setf.html")
    (setq operator "Body/s_setq.htm"
     "s_setq.html")
    (seventh function "Body/f_firstc.htm" "f_first.html")
    (shadow function "Body/f_shadow.htm" "f_shadow.html")
    (shadowing-import function "Body/f_shdw_i.htm"
     "f_shadowing-import.html")
    (shared-initialize generic-function "Body/f_shared.htm"
     "f_shared-initialize.html")
    (shiftf macro "Body/m_shiftf.htm" "m_shiftf.html")
    (short-float type "Body/t_short_.htm" "t_short-float.html")
    (short-float-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (short-float-negative-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (short-site-name function "Body/f_short_.htm"
     "f_short-site-name.html")
    (signal function "Body/f_signal.htm" "f_signal.html")
    (signed-byte type "Body/t_sgn_by.htm" "t_signed-byte.html")
    (signum function "Body/f_signum.htm" "f_signum.html")
    (simple-array type "Body/t_smp_ar.htm" "t_simple-array.html")
    (simple-base-string type "Body/t_smp_ba.htm"
     "t_simple-base-string.html")
    (simple-bit-vector type "Body/t_smp_bt.htm"
     "t_simple-bit-vector.html")
    (simple-bit-vector-p function "Body/f_smp_bt.htm"
     "f_simple-bit-vector-p.html")
    (simple-condition condition "Body/e_smp_cn.htm"
     "t_simple-condition.html")
    (simple-condition-format-arguments function "Body/f_smp_cn.htm"
     "f_simple-condition-format-control.html")
    (simple-condition-format-control function "Body/f_smp_cn.htm"
     "f_simple-condition-format-control.html")
    (simple-error condition "Body/e_smp_er.htm" "t_simple-error.html")
    (simple-string type "Body/t_smp_st.htm" "t_simple-string.html")
    (simple-string-p function "Body/f_smp_st.htm"
     "f_simple-string-p.html")
    (simple-type-error condition "Body/e_smp_tp.htm"
     "t_simple-type-error.html")
    (simple-vector type "Body/t_smp_ve.htm" "t_simple-vector.html")
    (simple-vector-p function "Body/f_smp_ve.htm"
     "f_simple-vector-p.html")
    (simple-warning condition "Body/e_smp_wa.htm" "t_simple-warning.html")
    (sin function "Body/f_sin_c.htm" "f_sin.html")
    (single-float type "Body/t_short_.htm" "t_short-float.html")
    (single-float-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (single-float-negative-epsilon constant "Body/v_short_.htm"
     "v_short-float-epsilon.html")
    (sinh function "Body/f_sinh_.htm" "f_sinh.html")
    (sixth function "Body/f_firstc.htm" "f_first.html")
    (sleep function "Body/f_sleep.htm" "f_sleep.html")
    (slot-boundp function "Body/f_slt_bo.htm" "f_slot-boundp.html")
    (slot-exists-p function "Body/f_slt_ex.htm" "f_slot-exists-p.html")
    (slot-makunbound function "Body/f_slt_ma.htm"
     "f_slot-makunbound.html")
    (slot-missing generic-function "Body/f_slt_mi.htm"
     "f_slot-missing.html")
    (slot-unbound generic-function "Body/f_slt_un.htm"
     "f_slot-unbound.html")
    (slot-value function "Body/f_slt_va.htm" "f_slot-value.html")
    (software-type function "Body/f_sw_tpc.htm" "f_software-type.html")
    (software-version function "Body/f_sw_tpc.htm" "f_software-type.html")
    (some function "Body/f_everyc.htm" "f_every.html")
    (sort function "Body/f_sort_.htm" "f_sort.html")
    (space declaration "Body/d_optimi.htm" "d_optimize.html")
    (special declaration "Body/d_specia.htm" "d_special.html")
    (special-operator-p function "Body/f_specia.htm"
     "f_special-operator-p.html")
    (speed declaration "Body/d_optimi.htm" "d_optimize.html")
    (sqrt function "Body/f_sqrt_.htm" "f_sqrt.html")
    (stable-sort function "Body/f_sort_.htm" "f_sort.html")
    (standard method-combination "Body/07_ffb.htm" "chap-7.html#sec_7_6_6_2")
    (standard-char type "Body/t_std_ch.htm" "t_standard-char.html")
    (standard-char-p function "Body/f_std_ch.htm"
     "f_standard-char-p.html")
    (standard-class class "Body/t_std_cl.htm" "t_standard-class.html")
    (standard-generic-function class "Body/t_std_ge.htm"
     "t_standard-generic-function.html")
    (standard-method class "Body/t_std_me.htm" "t_standard-method.html")
    (standard-object class "Body/t_std_ob.htm" "t_standard-object.html")
    (step macro "Body/m_step.htm" "m_step.html")
    (storage-condition condition "Body/e_storag.htm"
     "t_storage-condition.html")
    (store-value function "Body/f_abortc.htm" "f_abort.html")
    (store-value restart "Body/r_store_.htm" "r_store-value.html")
    (stream class "Body/t_stream.htm" "t_stream.html")
    (stream-element-type function "Body/f_stm_el.htm"
     "f_stream-element-type.html")
    (stream-error condition "Body/e_stm_er.htm" "t_stream-error.html")
    (stream-error-stream function "Body/f_stm_er.htm"
     "f_stream-error-stream.html")
    (stream-external-format function "Body/f_stm_ex.htm"
     "f_stream-external-format.html")
    (streamp function "Body/f_stmp.htm" "f_streamp.html")
    (string function "Body/f_string.htm" "f_string.html")
    (string class "Body/t_string.htm" "t_string.html")
    (string-capitalize function "Body/f_stg_up.htm"
     "f_string-upcase.html")
    (string-downcase function "Body/f_stg_up.htm" "f_string-upcase.html")
    (string-equal function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string-greaterp function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string-left-trim function "Body/f_stg_tr.htm" "f_string-trim.html")
    (string-lessp function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string-not-equal function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string-not-greaterp function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string-not-lessp function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string-right-trim function "Body/f_stg_tr.htm" "f_string-trim.html")
    (string-stream class "Body/t_stg_st.htm" "t_string-stream.html")
    (string-trim function "Body/f_stg_tr.htm" "f_string-trim.html")
    (string-upcase function "Body/f_stg_up.htm" "f_string-upcase.html")
    (string/= function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string< function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string<= function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string= function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string> function "Body/f_stgeq_.htm" "f_stringeq.html")
    (string>= function "Body/f_stgeq_.htm" "f_stringeq.html")
    (stringp function "Body/f_stgp.htm" "f_stringp.html")
    (structure-class class "Body/t_stu_cl.htm" "t_structure-class.html")
    (structure-object class "Body/t_stu_ob.htm" "t_structure-object.html")
    (style-warning condition "Body/e_style_.htm" "t_style-warning.html")
    (sublis function "Body/f_sublis.htm" "f_sublis.html")
    (subseq function "Body/f_subseq.htm" "f_subseq.html")
    (subsetp function "Body/f_subset.htm" "f_subsetp.html")
    (subst function "Body/f_substc.htm" "f_subst.html")
    (subst-if function "Body/f_substc.htm" "f_subst.html")
    (subst-if-not function "Body/f_substc.htm" "f_subst.html")
    (substitute function "Body/f_sbs_s.htm" "f_substitute.html")
    (substitute-if function "Body/f_sbs_s.htm" "f_substitute.html")
    (substitute-if-not function "Body/f_sbs_s.htm" "f_substitute.html")
    (subtypep function "Body/f_subtpp.htm" "f_subtypep.html")
    (svref function "Body/f_svref.htm" "f_svref.html")
    (sxhash function "Body/f_sxhash.htm" "f_sxhash.html")
    (symbol class "Body/t_symbol.htm" "t_symbol.html")
    (symbol-function function "Body/f_symb_1.htm"
     "f_symbol-function.html")
    (symbol-macrolet operator
      "Body/s_symbol.htm"
      "s_symbol-macrolet.html")
    (symbol-name function "Body/f_symb_2.htm" "f_symbol-name.html")
    (symbol-package function "Body/f_symb_3.htm" "f_symbol-package.html")
    (symbol-plist function "Body/f_symb_4.htm" "f_symbol-plist.html")
    (symbol-value function "Body/f_symb_5.htm" "f_symbol-value.html")
    (symbolp function "Body/f_symbol.htm" "f_symbolp.html")
    (synonym-stream class "Body/t_syn_st.htm" "t_synonym-stream.html")
    (synonym-stream-symbol function "Body/f_syn_st.htm"
     "f_synonym-stream-symbol.html")
    (t constant "Body/v_t.htm" "v_t.html")
    (t class "Body/t_t.htm" "t_t.html")
    (tagbody operator "Body/s_tagbod.htm" "s_tagbody.html")
    (tailp function "Body/f_ldiffc.htm" "f_ldiff.html")
    (tan function "Body/f_sin_c.htm" "f_sin.html")
    (tanh function "Body/f_sinh_.htm" "f_sinh.html")
    (tenth function "Body/f_firstc.htm" "f_first.html")
    (terpri function "Body/f_terpri.htm" "f_terpri.html")
    (the operator "Body/s_the.htm" "s_the.html")
    (third function "Body/f_firstc.htm" "f_first.html")
    (throw operator "Body/s_throw.htm" "s_throw.html")
    (time macro "Body/m_time.htm" "m_time.html")
    (trace macro "Body/m_tracec.htm" "m_trace.html")
    (translate-logical-pathname function "Body/f_tr_log.htm"
     "f_translate-logical-pathname.html")
    (translate-pathname function "Body/f_tr_pn.htm"
     "f_translate-pathname.html")
    (tree-equal function "Body/f_tree_e.htm" "f_tree-equal.html")
    (truename function "Body/f_tn.htm" "f_truename.html")
    (truncate function "Body/f_floorc.htm" "f_floor.html")
    (two-way-stream class "Body/t_two_wa.htm" "t_two-way-stream.html")
    (two-way-stream-input-stream function "Body/f_two_wa.htm"
     "f_two-way-stream-input-stream.html")
    (two-way-stream-output-stream function "Body/f_two_wa.htm"
     "f_two-way-stream-input-stream.html")
    (type declaration "Body/d_type.htm" "d_type.html")
    (type-error condition "Body/e_tp_err.htm" "t_type-error.html")
    (type-error-datum function "Body/f_tp_err.htm"
     "f_type-error-datum.html")
    (type-error-expected-type function "Body/f_tp_err.htm"
     "f_type-error-datum.html")
    (type-of function "Body/f_tp_of.htm" "f_type-of.html")
    (typecase macro "Body/m_tpcase.htm" "m_typecase.html")
    (typep function "Body/f_typep.htm" "f_typep.html")
    (unbound-slot condition "Body/e_unboun.htm" "t_unbound-slot.html")
    (unbound-slot-instance function "Body/f_unboun.htm"
     "f_unbound-slot-instance.html")
    (unbound-variable condition "Body/e_unbo_1.htm"
     "t_unbound-variable.html")
    (undefined-function condition "Body/e_undefi.htm"
     "t_undefined-function.html")
    (unexport function "Body/f_unexpo.htm" "f_unexport.html")
    (unintern function "Body/f_uninte.htm" "f_unintern.html")
    (union function "Body/f_unionc.htm" "f_union.html")
    (unless macro "Body/m_when_.htm" "m_when.html")
    (unread-char function "Body/f_unrd_c.htm" "f_unread-char.html")
    (unsigned-byte type "Body/t_unsgn_.htm" "t_unsigned-byte.html")
    (untrace macro "Body/m_tracec.htm" "m_trace.html")
    (unuse-package function "Body/f_unuse_.htm" "f_unuse-package.html")
    (unwind-protect operator "Body/s_unwind.htm" "s_unwind-protect.html")
    (update-instance-for-different-class generic-function "Body/f_update.htm"
     "f_update-instance-for-different-class.html")
    (update-instance-for-redefined-class generic-function "Body/f_upda_1.htm"
     "f_update-instance-for-redefined-class.html")
    (upgraded-array-element-type function "Body/f_upgr_1.htm"
     "f_upgraded-array-element-type.html")
    (upgraded-complex-part-type function "Body/f_upgrad.htm"
     "f_upgraded-complex-part-type.html")
    (upper-case-p function "Body/f_upper_.htm" "f_upper-case-p.html")
    (use-package function "Body/f_use_pk.htm" "f_use-package.html")
    (use-value function "Body/f_abortc.htm" "f_abort.html")
    (use-value restart "Body/r_use_va.htm" "r_use-value.html")
    (user-homedir-pathname function "Body/f_user_h.htm"
     "f_user-homedir-pathname.html")
    (values function "Body/f_values.htm" "f_values.html")
    (values type "Body/t_values.htm" "t_values.html")
    (values-list function "Body/f_vals_l.htm" "f_values-list.html")
    (vector function "Body/f_vector.htm" "f_vector.html")
    (vector class "Body/t_vector.htm" "t_vector.html")
    (vector-pop function "Body/f_vec_po.htm" "f_vector-pop.html")
    (vector-push function "Body/f_vec_ps.htm" "f_vector-push.html")
    (vector-push-extend function "Body/f_vec_ps.htm" "f_vector-push.html")
    (vectorp function "Body/f_vecp.htm" "f_vectorp.html")
    (warn function "Body/f_warn.htm" "f_warn.html")
    (warning condition "Body/e_warnin.htm" "t_warning.html")
    (when macro "Body/m_when_.htm" "m_when.html")
    (wild-pathname-p function "Body/f_wild_p.htm"
     "f_wild-pathname-p.html")
    (with-accessors macro
        "Body/m_w_acce.htm"
      "m_with-accessors.html")
    (with-compilation-unit macro
      "Body/m_w_comp.htm"
      "m_with-compilation-unit.html")
    (with-condition-restarts macro
        "Body/m_w_cnd_.htm"
      "m_with-condition-restarts.html")
    (with-hash-table-iterator macro
      "Body/m_w_hash.htm"
      "m_with-hash-table-iterator.html")
    (with-input-from-string macro
      "Body/m_w_in_f.htm"
      "m_with-input-from-string.html")
    (with-open-file macro "Body/m_w_open.htm" "m_with-open-file.html")
    (with-open-stream macro "Body/m_w_op_1.htm" "m_with-open-stream.html")
    (with-output-to-string macro
      "Body/m_w_out_.htm"
      "m_with-output-to-string.html")
    (with-package-iterator macro
      "Body/m_w_pkg_.htm"
      "m_with-package-iterator.html")
    (with-simple-restart macro
      "Body/m_w_smp_.htm"
      "m_with-simple-restart.html")
    (with-slots macro
        "Body/m_w_slts.htm"
      "m_with-slots.html")
    (with-standard-io-syntax
      macro
      "Body/m_w_std_.htm"
      "m_with-standard-io-syntax.html")
    (write function "Body/f_wr_pr.htm" "f_write.html")
    (write-byte function "Body/f_wr_by.htm" "f_write-byte.html")
    (write-char function "Body/f_wr_cha.htm" "f_write-char.html")
    (write-line function "Body/f_wr_stg.htm" "f_write-string.html")
    (write-sequence function "Body/f_wr_seq.htm" "f_write-sequence.html")
    (write-string function "Body/f_wr_stg.htm" "f_write-string.html")
    (write-to-string function "Body/f_wr_to_.htm"
     "f_write-to-string.html")
    (y-or-n-p function "Body/f_y_or_n.htm" "f_y-or-n-p.html")
    (yes-or-no-p function "Body/f_y_or_n.htm" "f_y-or-n-p.html")
    (zerop function "Body/f_zerop.htm" "f_zerop.html")))

;;; (SYMBOL CLHS-FILENAME METASPEC-FILENAME)
(defparameter *hyperspec-disambiguations*
  '((* "Body/a_st.htm" "x_st.html")
    (+ "Body/a_pl.htm" "x_pl.html")
    (- "Body/a__.htm" "x_-.html")
    (/ "Body/a_sl.htm" "x_sl.html")
    (abort "Body/a_abort.htm" "x_abort.html")
    (and "Body/a_and.htm" "x_and.html")
    (atom "Body/a_atom.htm" "x_atom.html")
    (bit "Body/a_bit.htm" "x_bit.html")
    (character "Body/a_ch.htm" "x_character.html")
    (complex "Body/a_comple.htm" "x_complex.html")
    (cons "Body/a_cons.htm" "x_cons.html")
    (continue "Body/a_contin.htm" "x_continue.html")
    (eql "Body/a_eql.htm" "x_eql.html")
    (error "Body/a_error.htm" "x_error.html")
    (float "Body/a_float.htm" "x_float.html")
    (function "Body/a_fn.htm" "x_function.html")
    (lambda "Body/a_lambda.htm" "x_lambda.html")
    (list "Body/a_list.htm" "x_list.html")
    (logical-pathname "Body/a_logica.htm" "x_logical-pathname.html")
    (member "Body/a_member.htm" "x_member.html")
    (method-combination "Body/a_method.htm" "x_method-combination.html")
    (mod "Body/a_mod.htm" "x_mod.html")
    (muffle-warning "Body/a_muffle.htm" "x_muffle-warning.html")
    (nil "Body/a_nil.htm" "x_nil.html")
    (not "Body/a_not.htm" "x_not.html")
    (null "Body/a_null.htm" "x_null.html")
    (or "Body/a_or.htm" "x_or.html")
    (pathname "Body/a_pn.htm" "x_pathname.html")
    (rational "Body/a_ration.htm" "x_rational.html")
    (setf "Body/a_setf.htm" nil)
    (store-value "Body/a_store_.htm" "x_store-value.html")
    (string "Body/a_string.htm" "x_string.html")
    (t "Body/a_t.htm" "x_t.html")
    (type "Body/a_type.htm" nil)
    (use-value "Body/a_use_va.htm" "x_use-value.html")
    (values "Body/a_values.htm" "x_values.html")
    (vector "Body/a_vector.htm" "x_vector.html")))

(defun make-hyperspec-name-to-locatives ()
  (let ((map (make-hash-table)))
    (loop for (name locative clhs-filename metaspec-filename)
            in *hyperspec-definitions*
          do (push (list (if (eq locative 'operator)
                             'macro
                             locative)
                         clhs-filename
                         metaspec-filename)
                   (gethash name map)))
    (loop for (name clhs-filename metaspec-filename)
            in *hyperspec-disambiguations*
          do (assert (<= 1 (length (gethash name map))))
             (push (list nil clhs-filename metaspec-filename)
                   (gethash name map)))
    map))

;;; A map with all the definitions and disambiguations in the spec
;;; with the form:
;;;
;;; NAME -> ((LOCATIVE-1 CLHS-FILENAME-1 METASPEC-FILENAME-1)
;;;          (LOCATIVE-2 CLHS-FILENAME-2 METASPEC-FILENAME-2) ...)
;;;
;;; The locative may be NIL for disambiguation pages.
(defparameter *hyperspec-name-to-locatives*
  (make-hyperspec-name-to-locatives))

(defparameter *hyperspec-definition-locative-types*
  (let ((locative-types (make-hash-table)))
    (loop for (name locative clhs-filename metaspec-filename)
            in *hyperspec-definitions*
          do (let ((locative-type (locative-type locative)))
               (unless (member locative-type '(go operator))
                 (setf (gethash locative-type locative-types) t))))
    ;; See KLUDGE in FIND-HYPERSPEC-DEFINITION-URL.
    (cons 'structure (hash-table-keys locative-types))))

;;; Find stuff in *HYPERSPEC-DEFINITIONS*. Return the URL
;;; corresponding to NAME and LOCATIVE. As a special case, LOCATIVE
;;; NIL refers to the disambiguation page.
;;;
;;; See *DOCUMENT-HYPERSPEC-ROOT* for what HYPERSPEC-ROOT may be.
(defun find-hyperspec-definition-url (name locative &optional hyperspec-root)
  (declare (special *hyperspec-name-to-locatives*))
  ;; KLUDGE: There are no structures in the spec, but on e.g. SBCL
  ;; (DREF 'PACKAGE 'TYPE) ==> #<DREF PACKAGE STRUCTURE>. To be able
  ;; to find the CLHS entry, the correct general solution is to try
  ;; the locative supertypes.
  (when (eq (unlist1 locative) 'structure)
    (setq locative 'class))
  (let* ((entries (gethash name *hyperspec-name-to-locatives*))
         (entry (if locative
                    (find (unlist1 locative) entries :key #'first
                          :test #'equal)
                    ;; The disambiguation page is first, else there
                    ;; is only one.
                    (first entries))))
    (when entry
      (destructuring-bind (locative clhs-filename &optional metaspec-filename)
          entry
        (values (hyperspec-link hyperspec-root clhs-filename metaspec-filename)
                locative)))))

(defun unlist1 (obj)
  (if (and (listp obj) (= (length obj) 1))
      (first obj)
      obj))

(defun hyperspec-locatives-for-name (name)
  (loop for (locative *) in (gethash name *hyperspec-name-to-locatives*)
        collect locative))


;;;; Low-level interface to HyperSpec sections

(eval-when (:load-toplevel :compile-toplevel :execute)
  (defun loop-kw (string)
    (list (format nil "loop:~A" string) string (format nil ":~A" string))))

;;; (CLHS-FILENAME SECTION-ID TITLE &REST ALIAS-KINDS-AND-ALIASES)
;;;
;;; For example, ALIAS-KINDS-AND-ALIASES is (:FORMAT-DIRECTIVE "~C")
;;; for "Tilde C: Character". There are aliases for
;;; :READER-MACRO-CHARs, as well. The alias may be a single string or
;;; a list of them (see :LOOP-KEYWORD below).
;;;
;;; The Metaspec filename is given by SECTION-ID-TO-METASPEC-FILENAME.
(defparameter *hyperspec-sections*
  `(("00_" "0" "Credits")
    ("01_" "1" "Introduction")
    ("01_a" "1.1" "Scope, Purpose, and History")
    ("01_aa" "1.1.1" "Scope and Purpose")
    ("01_ab" "1.1.2" "History")
    ("01_b" "1.2" "Organization of the Document")
    ("01_c" "1.3" "Referenced Publications")
    ("01_d" "1.4" "Definitions")
    ("01_da" "1.4.1" "Notational Conventions")
    ("01_daa" "1.4.1.1" "Font Key")
    ("01_dab" "1.4.1.2" "Modified BNF Syntax")
    ("01_daba" "1.4.1.2.1" "Splicing in Modified BNF Syntax")
    ("01_dabb" "1.4.1.2.2" "Indirection in Modified BNF Syntax")
    ("01_dabc" "1.4.1.2.3"
     "Additional Uses for Indirect Definitions in Modified BNF Syntax")
    ("01_dac" "1.4.1.3" "Special Symbols")
    ("01_dad" "1.4.1.4" "Objects with Multiple Notations")
    ("01_dada" "1.4.1.4.1" "Case in Symbols")
    ("01_dadb" "1.4.1.4.2" "Numbers")
    ("01_dadc" "1.4.1.4.3" "Use of the Dot Character")
    ("01_dadd" "1.4.1.4.4" "NIL")
    ("01_dae" "1.4.1.5" "Designators")
    ("01_daf" "1.4.1.6" "Nonsense Words")
    ("01_db" "1.4.2" "Error Terminology")
    ("01_dc" "1.4.3" "Sections Not Formally Part Of This Standard")
    ("01_dd" "1.4.4" "Interpreting Dictionary Entries")
    ("01_dda" "1.4.4.1" "The ``Affected By'' Section of a Dictionary Entry")
    ("01_ddb" "1.4.4.2" "The ``Arguments'' Section of a Dictionary Entry")
    ("01_ddc" "1.4.4.3"
     "The ``Arguments and Values'' Section of a Dictionary Entry")
    ("01_ddd" "1.4.4.4"
     "The ``Binding Types Affected'' Section of a Dictionary Entry")
    ("01_dde" "1.4.4.5"
     "The ``Class Precedence List'' Section of a Dictionary Entry")
    ("01_ddf" "1.4.4.6" "Dictionary Entries for Type Specifiers")
    ("01_ddfa" "1.4.4.6.1"
     "The ``Compound Type Specifier Kind'' Section of a Dictionary Entry")
    ("01_ddfb" "1.4.4.6.2"
     "The ``Compound Type Specifier Syntax'' Section of a Dictionary Entry")
    ("01_ddfc" "1.4.4.6.3"
     "The ``Compound Type Specifier Arguments'' Section of a Dictionary Entry")
    ("01_ddfd" "1.4.4.6.4"
     "The ``Compound Type Specifier Description'' Section of a Dictionary Entry")
    ("01_ddg" "1.4.4.7" "The ``Constant Value'' Section of a Dictionary Entry")
    ("01_ddh" "1.4.4.8" "The ``Description'' Section of a Dictionary Entry")
    ("01_ddi" "1.4.4.9" "The ``Examples'' Section of a Dictionary Entry")
    ("01_ddj" "1.4.4.10"
     "The ``Exceptional Situations'' Section of a Dictionary Entry")
    ("01_ddk" "1.4.4.11" "The ``Initial Value'' Section of a Dictionary Entry")
    ("01_ddl" "1.4.4.12"
     "The ``Argument Precedence Order'' Section of a Dictionary Entry")
    ("01_ddm" "1.4.4.13"
     "The ``Method Signature'' Section of a Dictionary Entry")
    ("01_ddn" "1.4.4.14" "The ``Name'' Section of a Dictionary Entry")
    ("01_ddo" "1.4.4.15" "The ``Notes'' Section of a Dictionary Entry")
    ("01_ddp" "1.4.4.16" "The ``Pronunciation'' Section of a Dictionary Entry")
    ("01_ddq" "1.4.4.17" "The ``See Also'' Section of a Dictionary Entry")
    ("01_ddr" "1.4.4.18" "The ``Side Effects'' Section of a Dictionary Entry")
    ("01_dds" "1.4.4.19" "The ``Supertypes'' Section of a Dictionary Entry")
    ("01_ddt" "1.4.4.20" "The ``Syntax'' Section of a Dictionary Entry")
    ("01_ddta" "1.4.4.20.1"
     "Special ``Syntax'' Notations for Overloaded Operators")
    ("01_ddtb" "1.4.4.20.2" "Naming Conventions for Rest Parameters")
    ("01_ddtc" "1.4.4.20.3"
     "Requiring Non-Null Rest Parameters in the ``Syntax'' Section")
    ("01_ddtd" "1.4.4.20.4" "Return values in the ``Syntax'' Section")
    ("01_ddtda"
     "1.4.4.20.4.1" "No Arguments or Values in the ``Syntax'' Section")
    ("01_ddtdb" "1.4.4.20.4.2"
     "Unconditional Transfer of Control in the ``Syntax'' Section")
    ("01_ddu" "1.4.4.21" "The ``Valid Context'' Section of a Dictionary Entry")
    ("01_ddv" "1.4.4.22" "The ``Value Type'' Section of a Dictionary Entry")
    ("01_e" "1.5" "Conformance")
    ("01_ea" "1.5.1" "Conforming Implementations")
    ("01_eaa" "1.5.1.1" "Required Language Features")
    ("01_eab" "1.5.1.2" "Documentation of Implementation-Dependent Features")
    ("01_eac" "1.5.1.3" "Documentation of Extensions")
    ("01_ead" "1.5.1.4" "Treatment of Exceptional Situations")
    ("01_eada" "1.5.1.4.1"
     "Resolution of Apparent Conflicts in Exceptional Situations")
    ("01_eadaa" "1.5.1.4.1.1"
     "Examples of Resolution of Apparent Conflicts in Exceptional Situations")
    ("01_eae" "1.5.1.5" "Conformance Statement")
    ("01_eb" "1.5.2" "Conforming Programs")
    ("01_eba" "1.5.2.1" "Use of Implementation-Defined Language Features")
    ("01_ebaa" "1.5.2.1.1" "Use of Read-Time Conditionals")
    ("01_ebb" "1.5.2.2" "Character Set for Portable Code")
    ("01_f" "1.6" "Language Extensions")
    ("01_g" "1.7" "Language Subsets")
    ("01_h" "1.8" "Deprecated Language Features")
    ("01_ha" "1.8.1" "Deprecated Functions")
    ("01_hb" "1.8.2" "Deprecated Argument Conventions")
    ("01_hc" "1.8.3" "Deprecated Variables")
    ("01_hd" "1.8.4" "Deprecated Reader Syntax")
    ("01_i" "1.9" "Symbols in the COMMON-LISP Package")
    ("02_" "2" "Syntax")
    ("02_a" "2.1" "Character Syntax")
    ("02_aa" "2.1.1" "Readtables")
    ("02_aaa" "2.1.1.1" "The Current Readtable")
    ("02_aab" "2.1.1.2" "The Standard Readtable")
    ("02_aac" "2.1.1.3" "The Initial Readtable")
    ("02_ab" "2.1.2" "Variables that affect the Lisp Reader")
    ("02_ac" "2.1.3" "Standard Characters")
    ("02_ad" "2.1.4" "Character Syntax Types")
    ("02_ada" "2.1.4.1" "Constituent Characters")
    ("02_adb" "2.1.4.2" "Constituent Traits")
    ("02_adc" "2.1.4.3" "Invalid Characters")
    ("02_add" "2.1.4.4" "Macro Characters")
    ("02_ade" "2.1.4.5" "Multiple Escape Characters")
    ("02_adea" "2.1.4.5.1" "Examples of Multiple Escape Characters")
    ("02_adf" "2.1.4.6" "Single Escape Character")
    ("02_adfa" "2.1.4.6.1" "Examples of Single Escape Characters")
    ("02_adg" "2.1.4.7" "Whitespace Characters")
    ("02_adga" "2.1.4.7.1" "Examples of Whitespace Characters")
    ("02_b" "2.2" "Reader Algorithm")
    ("02_c" "2.3" "Interpretation of Tokens")
    ("02_ca" "2.3.1" "Numbers as Tokens")
    ("02_caa" "2.3.1.1" "Potential Numbers as Tokens")
    ("02_caaa" "2.3.1.1.1" "Escape Characters and Potential Numbers")
    ("02_caab" "2.3.1.1.2" "Examples of Potential Numbers")
    ("02_cb" "2.3.2" "Constructing Numbers from Tokens")
    ("02_cba" "2.3.2.1" "Syntax of a Rational")
    ("02_cbaa" "2.3.2.1.1" "Syntax of an Integer")
    ("02_cbab" "2.3.2.1.2" "Syntax of a Ratio")
    ("02_cbb" "2.3.2.2" "Syntax of a Float")
    ("02_cbc" "2.3.2.3" "Syntax of a Complex")
    ("02_cc" "2.3.3" "The Consing Dot")
    ("02_cd" "2.3.4" "Symbols as Tokens")
    ("02_ce" "2.3.5" "Valid Patterns for Tokens")
    ("02_cf" "2.3.6" "Package System Consistency Rules")
    ("02_d" "2.4" "Standard Macro Characters")
    ("02_da" "2.4.1" "Left-Parenthesis" :reader-macro-char "(")
    ("02_db" "2.4.2" "Right-Parenthesis" :reader-macro-char ")")
    ("02_dc" "2.4.3" "Single-Quote" :reader-macro-char "'")
    ("02_dca" "2.4.3.1" "Examples of Single-Quote")
    ("02_dd" "2.4.4" "Semicolon" :reader-macro-char ";")
    ("02_dda" "2.4.4.1" "Examples of Semicolon")
    ("02_ddb" "2.4.4.2" "Notes about Style for Semicolon")
    ("02_ddba" "2.4.4.2.1" "Use of Single Semicolon")
    ("02_ddbb" "2.4.4.2.2" "Use of Double Semicolon")
    ("02_ddbc" "2.4.4.2.3" "Use of Triple Semicolon")
    ("02_ddbd" "2.4.4.2.4" "Use of Quadruple Semicolon")
    ("02_ddbe" "2.4.4.2.5" "Examples of Style for Semicolon")
    ("02_de" "2.4.5" "Double-Quote" :reader-macro-char "\"")
    ("02_df" "2.4.6" "Backquote" :reader-macro-char "`")
    ("02_dfa" "2.4.6.1" "Notes about Backquote")
    ("02_dg" "2.4.7" "Comma" :reader-macro-char ",")
    ("02_dh" "2.4.8" "Sharpsign" :reader-macro-char "#")
    ("02_dha" "2.4.8.1" "Sharpsign Backslash" :reader-macro-char "#\\")
    ("02_dhb" "2.4.8.2" "Sharpsign Single-Quote" :reader-macro-char "#'")
    ("02_dhc" "2.4.8.3" "Sharpsign Left-Parenthesis" :reader-macro-char "#(")
    ("02_dhd" "2.4.8.4" "Sharpsign Asterisk" :reader-macro-char "#*")
    ("02_dhda" "2.4.8.4.1" "Examples of Sharpsign Asterisk")
    ("02_dhe" "2.4.8.5" "Sharpsign Colon" :reader-macro-char "#:")
    ("02_dhf" "2.4.8.6" "Sharpsign Dot" :reader-macro-char "#.")
    ("02_dhg" "2.4.8.7" "Sharpsign B" :reader-macro-char "#B")
    ("02_dhh" "2.4.8.8" "Sharpsign O" :reader-macro-char "#O")
    ("02_dhi" "2.4.8.9" "Sharpsign X" :reader-macro-char "#X")
    ("02_dhj" "2.4.8.10" "Sharpsign R" :reader-macro-char "#R")
    ("02_dhk" "2.4.8.11" "Sharpsign C" :reader-macro-char "#C")
    ("02_dhl" "2.4.8.12" "Sharpsign A" :reader-macro-char "#A")
    ("02_dhm" "2.4.8.13" "Sharpsign S" :reader-macro-char "#S")
    ("02_dhn" "2.4.8.14" "Sharpsign P" :reader-macro-char "#P")
    ("02_dho" "2.4.8.15" "Sharpsign Equal-Sign" :reader-macro-char "#=")
    ("02_dhp" "2.4.8.16" "Sharpsign Sharpsign" :reader-macro-char "##")
    ("02_dhq" "2.4.8.17" "Sharpsign Plus" :reader-macro-char "#+")
    ("02_dhr" "2.4.8.18" "Sharpsign Minus" :reader-macro-char "#-")
    ("02_dhs" "2.4.8.19" "Sharpsign Vertical-Bar" :reader-macro-char "#|")
    ("02_dhsa" "2.4.8.19.1" "Examples of Sharpsign Vertical-Bar")
    ("02_dhsb" "2.4.8.19.2" "Notes about Style for Sharpsign Vertical-Bar")
    ("02_dht" "2.4.8.20" "Sharpsign Less-Than-Sign" :reader-macro-char "#<")
    ("02_dhu" "2.4.8.21" "Sharpsign Whitespace")
    ("02_dhv" "2.4.8.22" "Sharpsign Right-Parenthesis" :reader-macro-char "#)")
    ("02_di" "2.4.9" "Re-Reading Abbreviated Expressions")
    ("03_" "3" "Evaluation and Compilation")
    ("03_a" "3.1" "Evaluation")
    ("03_aa" "3.1.1" "Introduction to Environments")
    ("03_aaa" "3.1.1.1" "The Global Environment")
    ("03_aab" "3.1.1.2" "Dynamic Environments")
    ("03_aac" "3.1.1.3" "Lexical Environments")
    ("03_aaca" "3.1.1.3.1" "The Null Lexical Environment")
    ("03_aad" "3.1.1.4" "Environment Objects")
    ("03_ab" "3.1.2" "The Evaluation Model")
    ("03_aba" "3.1.2.1" "Form Evaluation")
    ("03_abaa" "3.1.2.1.1" "Symbols as Forms")
    ("03_abaaa" "3.1.2.1.1.1" "Lexical Variables")
    ("03_abaab" "3.1.2.1.1.2" "Dynamic Variables")
    ("03_abaac" "3.1.2.1.1.3" "Constant Variables")
    ("03_abaad" "3.1.2.1.1.4"
     "Symbols Naming Both Lexical and Dynamic Variables")
    ("03_abab" "3.1.2.1.2" "Conses as Forms")
    ("03_ababa" "3.1.2.1.2.1" "Special Forms")
    ("03_ababb" "3.1.2.1.2.2" "Macro Forms")
    ("03_ababc" "3.1.2.1.2.3" "Function Forms")
    ("03_ababd" "3.1.2.1.2.4" "Lambda Forms")
    ("03_abac" "3.1.2.1.3" "Self-Evaluating Objects")
    ("03_abaca" "3.1.2.1.3.1" "Examples of Self-Evaluating Objects")
    ("03_ac" "3.1.3" "Lambda Expressions")
    ("03_ad" "3.1.4" "Closures and Lexical Binding")
    ("03_ae" "3.1.5" "Shadowing")
    ("03_af" "3.1.6" "Extent")
    ("03_ag" "3.1.7" "Return Values")
    ("03_b" "3.2" "Compilation")
    ("03_ba" "3.2.1" "Compiler Terminology")
    ("03_bb" "3.2.2" "Compilation Semantics")
    ("03_bba" "3.2.2.1" "Compiler Macros")
    ("03_bbaa" "3.2.2.1.1" "Purpose of Compiler Macros")
    ("03_bbab" "3.2.2.1.2" "Naming of Compiler Macros")
    ("03_bbac" "3.2.2.1.3" "When Compiler Macros Are Used")
    ("03_bbaca" "3.2.2.1.3.1"
     "Notes about the Implementation of Compiler Macros")
    ("03_bbb" "3.2.2.2" "Minimal Compilation")
    ("03_bbc" "3.2.2.3" "Semantic Constraints")
    ("03_bc" "3.2.3" "File Compilation")
    ("03_bca" "3.2.3.1" "Processing of Top Level Forms")
    ("03_bcaa" "3.2.3.1.1" "Processing of Defining Macros")
    ("03_bcab" "3.2.3.1.2" "Constraints on Macros and Compiler Macros")
    ("03_bd" "3.2.4" "Literal Objects in Compiled Files")
    ("03_bda" "3.2.4.1" "Externalizable Objects")
    ("03_bdb" "3.2.4.2" "Similarity of Literal Objects")
    ("03_bdba" "3.2.4.2.1" "Similarity of Aggregate Objects")
    ("03_bdbb" "3.2.4.2.2" "Definition of Similarity")
    ("03_bdc" "3.2.4.3" "Extensions to Similarity Rules")
    ("03_bdd" "3.2.4.4" "Additional Constraints on Externalizable Objects")
    ("03_be" "3.2.5" "Exceptional Situations in the Compiler")
    ("03_c" "3.3" "Declarations")
    ("03_ca" "3.3.1" "Minimal Declaration Processing Requirements")
    ("03_cb" "3.3.2" "Declaration Specifiers")
    ("03_cc" "3.3.3" "Declaration Identifiers")
    ("03_cca" "3.3.3.1" "Shorthand notation for Type Declarations")
    ("03_cd" "3.3.4" "Declaration Scope")
    ("03_cda" "3.3.4.1" "Examples of Declaration Scope")
    ("03_d" "3.4" "Lambda Lists")
    ("03_da" "3.4.1" "Ordinary Lambda Lists")
    ("03_daa" "3.4.1.1" "Specifiers for the required parameters")
    ("03_dab" "3.4.1.2" "Specifiers for optional parameters")
    ("03_dac" "3.4.1.3" "A specifier for a rest parameter")
    ("03_dad" "3.4.1.4" "Specifiers for keyword parameters")
    ("03_dada" "3.4.1.4.1" "Suppressing Keyword Argument Checking")
    ("03_dadaa" "3.4.1.4.1.1"
     "Examples of Suppressing Keyword Argument Checking")
    ("03_dae" "3.4.1.5" "Specifiers for &aux variables")
    ("03_daf" "3.4.1.6" "Examples of Ordinary Lambda Lists")
    ("03_db" "3.4.2" "Generic Function Lambda Lists")
    ("03_dc" "3.4.3" "Specialized Lambda Lists")
    ("03_dd" "3.4.4" "Macro Lambda Lists")
    ("03_dda" "3.4.4.1" "Destructuring by Lambda Lists")
    ("03_ddaa" "3.4.4.1.1" "Data-directed Destructuring by Lambda Lists")
    ("03_ddaaa" "3.4.4.1.1.1"
     "Examples of Data-directed Destructuring by Lambda Lists")
    ("03_ddab" "3.4.4.1.2" "Lambda-list-directed Destructuring by Lambda Lists")
    ("03_de" "3.4.5" "Destructuring Lambda Lists")
    ("03_df" "3.4.6" "Boa Lambda Lists")
    ("03_dg" "3.4.7" "Defsetf Lambda Lists")
    ("03_dh" "3.4.8" "Deftype Lambda Lists")
    ("03_di" "3.4.9" "Define-modify-macro Lambda Lists")
    ("03_dj" "3.4.10" "Define-method-combination Arguments Lambda Lists")
    ("03_dk" "3.4.11"
     "Syntactic Interaction of Documentation Strings and Declarations")
    ("03_e" "3.5" "Error Checking in Function Calls")
    ("03_ea" "3.5.1" "Argument Mismatch Detection")
    ("03_eaa" "3.5.1.1" "Safe and Unsafe Calls")
    ("03_eaaa" "3.5.1.1.1" "Error Detection Time in Safe Calls")
    ("03_eab" "3.5.1.2" "Too Few Arguments")
    ("03_eac" "3.5.1.3" "Too Many Arguments")
    ("03_ead" "3.5.1.4" "Unrecognized Keyword Arguments")
    ("03_eae" "3.5.1.5" "Invalid Keyword Arguments")
    ("03_eaf" "3.5.1.6" "Odd Number of Keyword Arguments")
    ("03_eag" "3.5.1.7" "Destructuring Mismatch")
    ("03_eah" "3.5.1.8" "Errors When Calling a Next Method")
    ("03_f" "3.6" "Traversal Rules and Side Effects")
    ("03_g" "3.7" "Destructive Operations")
    ("03_ga" "3.7.1" "Modification of Literal Objects")
    ("03_gb" "3.7.2" "Transfer of Control during a Destructive Operation")
    ("03_gba" "3.7.2.1"
     "Examples of Transfer of Control during a Destructive Operation")
    ("c_evalua" "3.8" "The Evaluation and Compilation Dictionary")
    ("04_" "4" "Types and Classes")
    ("04_a" "4.1" "Introduction")
    ("04_b" "4.2" "Types")
    ("04_ba" "4.2.1" "Data Type Definition")
    ("04_bb" "4.2.2" "Type Relationships")
    ("04_bc" "4.2.3" "Type Specifiers")
    ("04_c" "4.3" "Classes")
    ("04_ca" "4.3.1" "Introduction to Classes")
    ("04_caa" "4.3.1.1" "Standard Metaclasses")
    ("04_cb" "4.3.2" "Defining Classes")
    ("04_cc" "4.3.3" "Creating Instances of Classes")
    ("04_cd" "4.3.4" "Inheritance")
    ("04_cda" "4.3.4.1" "Examples of Inheritance")
    ("04_cdb" "4.3.4.2" "Inheritance of Class Options")
    ("04_ce" "4.3.5" "Determining the Class Precedence List")
    ("04_cea" "4.3.5.1" "Topological Sorting")
    ("04_ceb" "4.3.5.2" "Examples of Class Precedence List Determination")
    ("04_cf" "4.3.6" "Redefining Classes")
    ("04_cfa" "4.3.6.1" "Modifying the Structure of Instances")
    ("04_cfb" "4.3.6.2" "Initializing Newly Added Local Slots")
    ("04_cfc" "4.3.6.3" "Customizing Class Redefinition")
    ("04_cg" "4.3.7" "Integrating Types and Classes")
    ("c_types_" "4.4" "The Types and Classes Dictionary")
    ("05_" "5" "Data and Control Flow")
    ("05_a" "5.1" "Generalized Reference")
    ("05_aa" "5.1.1" "Overview of Places and Generalized Reference")
    ("05_aaa" "5.1.1.1" "Evaluation of Subforms to Places")
    ("05_aaaa" "5.1.1.1.1" "Examples of Evaluation of Subforms to Places")
    ("05_aab" "5.1.1.2" "Setf Expansions")
    ("05_aaba" "5.1.1.2.1" "Examples of Setf Expansions")
    ("05_ab" "5.1.2" "Kinds of Places")
    ("05_aba" "5.1.2.1" "Variable Names as Places")
    ("05_abb" "5.1.2.2" "Function Call Forms as Places")
    ("05_abc" "5.1.2.3" "VALUES Forms as Places")
    ("05_abd" "5.1.2.4" "THE Forms as Places")
    ("05_abe" "5.1.2.5" "APPLY Forms as Places")
    ("05_abf" "5.1.2.6" "Setf Expansions and Places")
    ("05_abg" "5.1.2.7" "Macro Forms as Places")
    ("05_abh" "5.1.2.8" "Symbol Macros as Places")
    ("05_abi" "5.1.2.9" "Other Compound Forms as Places")
    ("05_ac" "5.1.3" "Treatment of Other Macros Based on SETF")
    ("05_b" "5.2" "Transfer of Control to an Exit Point")
    ("c_data_a" "5.3" "The Data and Control Flow Dictionary")
    ("06_" "6" "Iteration")
    ("06_a" "6.1" "The LOOP Facility")
    ("06_aa" "6.1.1" "Overview of the Loop Facility")
    ("06_aaa" "6.1.1.1" "Simple vs Extended Loop")
    ("06_aaaa" "6.1.1.1.1" "Simple Loop")
    ("06_aaab" "6.1.1.1.2" "Extended Loop")
    ("06_aab" "6.1.1.2" "Loop Keywords")
    ("06_aac" "6.1.1.3" "Parsing Loop Clauses")
    ("06_aad" "6.1.1.4" "Expanding Loop Forms")
    ("06_aae" "6.1.1.5" "Summary of Loop Clauses")
    ("06_aaea" "6.1.1.5.1"
     "Summary of Variable Initialization and Stepping Clauses")
    ("06_aaeb" "6.1.1.5.2" "Summary of Value Accumulation Clauses")
    ("06_aaec" "6.1.1.5.3" "Summary of Termaxation Test Clauses")
    ("06_aaed" "6.1.1.5.4" "Summary of Unconditional Execution Clauses")
    ("06_aaee" "6.1.1.5.5" "Summary of Conditional Execution Clauses")
    ("06_aaef" "6.1.1.5.6" "Summary of Miscellaneous Clauses")
    ("06_aaf" "6.1.1.6" "Order of Execution")
    ("06_aag" "6.1.1.7" "Destructuring")
    ("06_aah" "6.1.1.8" "Restrictions on Side-Effects")
    ("06_ab" "6.1.2" "Variable Initialization and Stepping Clauses")
    ("06_aba" "6.1.2.1" "Iteration Control"
     ;; These occur in multiple subsections.
     :loop-keyword (,@(loop-kw "for")
                    ,@(loop-kw "as")
                    ,@(loop-kw "in")
                    ,@(loop-kw "by")
                    ,@(loop-kw "being")
                    ,@(loop-kw "each")
                    ,@(loop-kw "the")
                    ,@(loop-kw "of")))
    ("06_abaa" "6.1.2.1.1" "The for-as-arithmetic subclause"
     :loop-keyword (,@(loop-kw "from")
                    ,@(loop-kw "downfrom")
                    ,@(loop-kw "upfrom")
                    ,@(loop-kw "to")
                    ,@(loop-kw "downto")
                    ,@(loop-kw "upto")
                    ,@(loop-kw "below")
                    ,@(loop-kw "above")))
    ("06_abaaa" "6.1.2.1.1.1" "Examples of for-as-arithmetic subclause")
    ("06_abab" "6.1.2.1.2" "The for-as-in-list subclause")
    ("06_ababa" "6.1.2.1.2.1" "Examples of for-as-in-list subclause")
    ("06_abac" "6.1.2.1.3" "The for-as-on-list subclause"
     :loop-keyword (,@(loop-kw "on")))
    ("06_abaca" "6.1.2.1.3.1" "Examples of for-as-on-list subclause")
    ("06_abad" "6.1.2.1.4" "The for-as-equals-then subclause"
     :loop-keyword (,@(loop-kw "=")
                    ,@(loop-kw "then")))
    ("06_abada" "6.1.2.1.4.1" "Examples of for-as-equals-then subclause")
    ("06_abae" "6.1.2.1.5" "The for-as-across subclause"
     :loop-keyword (,@(loop-kw "across")))
    ("06_abaea" "6.1.2.1.5.1" "Examples of for-as-across subclause")
    ("06_abaf" "6.1.2.1.6" "The for-as-hash subclause"
     :loop-keyword (,@(loop-kw "hash-key")
                    ,@(loop-kw "hash-value")
                    ,@(loop-kw "using")))
    ("06_abag" "6.1.2.1.7" "The for-as-package subclause"
     :loop-keyword (,@(loop-kw "present-symbol")
                    ,@(loop-kw "symbol")
                    ,@(loop-kw "external-symbol")))
    ("06_abaga" "6.1.2.1.7.1" "Examples of for-as-package subclause")
    ("06_abb" "6.1.2.2" "Local Variable Initializations"
     :loop-keyword ( ,@(loop-kw "with")))
    ("06_abba" "6.1.2.2.1" "Examples of WITH clause")
    ("06_ac" "6.1.3" "Value Accumulation Clauses"
     :loop-keyword (,@(loop-kw "collect")
                    ,@(loop-kw "collecting")
                    ,@(loop-kw "append") ,@(loop-kw "appending")
                    ,@(loop-kw "nconc") ,@(loop-kw "noncing")
                    ,@(loop-kw "sum") ,@(loop-kw "summing")
                    ,@(loop-kw "count") ,@(loop-kw "counting")
                    ,@(loop-kw "minimize") ,@(loop-kw "minimizing")
                    ,@(loop-kw "maximize") ,@(loop-kw "maximizing")))
    ("06_aca" "6.1.3.1" "Examples of COLLECT clause")
    ("06_acb" "6.1.3.2" "Examples of APPEND and NCONC clauses")
    ("06_acc" "6.1.3.3" "Examples of COUNT clause")
    ("06_acd" "6.1.3.4" "Examples of MAXIMIZE and MINIMIZE clauses")
    ("06_ace" "6.1.3.5" "Examples of SUM clause")
    ("06_ad" "6.1.4" "Termination Test Clauses"
     :loop-keyword (,@(loop-kw "repeat")
                    ,@(loop-kw "while")
                    ,@(loop-kw "until")
                    ,@(loop-kw "always")
                    ,@(loop-kw "never")
                    ,@(loop-kw "thereis")))
    ("06_ada" "6.1.4.1" "Examples of REPEAT clause")
    ("06_adb" "6.1.4.2" "Examples of ALWAYS, NEVER, and THEREIS clauses")
    ("06_adc" "6.1.4.3" "Examples of WHILE and UNTIL clauses")
    ("06_ae" "6.1.5" "Unconditional Execution Clauses"
     :loop-keyword (,@(loop-kw "do") ,@(loop-kw "doing") ,@(loop-kw "return")))
    ("06_aea" "6.1.5.1" "Examples of unconditional execution")
    ("06_af" "6.1.6" "Conditional Execution Clauses"
     :loop-keyword (,@(loop-kw "if")
                    ,@(loop-kw "when")
                    ,@(loop-kw "unless")
                    ,@(loop-kw "else")
                    ,@(loop-kw "end")))
    ("06_afa" "6.1.6.1" "Examples of WHEN clause")
    ("06_ag" "6.1.7" "Miscellaneous Clauses")
    ("06_aga" "6.1.7.1" "Control Transfer Clauses"
     :loop-keyword (,@(loop-kw "named")))
    ("06_agaa" "6.1.7.1.1" "Examples of NAMED clause")
    ("06_agb" "6.1.7.2" "Initial and Final Execution"
     :loop-keyword (,@(loop-kw "initially")
                    ,@(loop-kw "finally")))
    ("06_ah" "6.1.8" "Examples of Miscellaneous Loop Features")
    ("06_aha" "6.1.8.1" "Examples of clause grouping")
    ("06_ai" "6.1.9" "Notes about Loop")
    ("c_iterat" "6.2" "The Iteration Dictionary")
    ("07_" "7" "Objects")
    ("07_a" "7.1" "Object Creation and Initialization")
    ("07_aa" "7.1.1" "Initialization Arguments")
    ("07_ab" "7.1.2" "Declaring the Validity of Initialization Arguments")
    ("07_ac" "7.1.3" "Defaulting of Initialization Arguments")
    ("07_ad" "7.1.4" "Rules for Initialization Arguments")
    ("07_ae" "7.1.5" "Shared-Initialize")
    ("07_af" "7.1.6" "Initialize-Instance")
    ("07_ag" "7.1.7" "Definitions of Make-Instance and Initialize-Instance")
    ("07_b" "7.2" "Changing the Class of an Instance")
    ("07_ba" "7.2.1" "Modifying the Structure of the Instance")
    ("07_bb" "7.2.2" "Initializing Newly Added Local Slots")
    ("07_bc" "7.2.3" "Customizing the Change of Class of an Instance")
    ("07_c" "7.3" "Reinitializing an Instance")
    ("07_ca" "7.3.1" "Customizing Reinitialization")
    ("07_d" "7.4" "Meta-Objects")
    ("07_da" "7.4.1" "Standard Meta-objects")
    ("07_e" "7.5" "Slots")
    ("07_ea" "7.5.1" "Introduction to Slots")
    ("07_eb" "7.5.2" "Accessing Slots")
    ("07_ec" "7.5.3" "Inheritance of Slots and Slot Options")
    ("07_f" "7.6" "Generic Functions and Methods")
    ("07_fa" "7.6.1" "Introduction to Generic Functions")
    ("07_fb" "7.6.2" "Introduction to Methods")
    ("07_fc" "7.6.3" "Agreement on Parameter Specializers and Qualifiers")
    ("07_fd" "7.6.4"
     "Congruent Lambda-lists for all Methods of a Generic Function")
    ("07_fe" "7.6.5" "Keyword Arguments in Generic Functions and Methods")
    ("07_fea" "7.6.5.1"
     "Examples of Keyword Arguments in Generic Functions and Methods")
    ("07_ff" "7.6.6" "Method Selection and Combination")
    ("07_ffa" "7.6.6.1" "Determining the Effective Method")
    ("07_ffaa" "7.6.6.1.1" "Selecting the Applicable Methods")
    ("07_ffab" "7.6.6.1.2" "Sorting the Applicable Methods by Precedence Order")
    ("07_ffac" "7.6.6.1.3"
     "Applying method combination to the sorted list of applicable methods")
    ("07_ffb" "7.6.6.2" "Standard Method Combination")
    ("07_ffc" "7.6.6.3" "Declarative Method Combination")
    ("07_ffd" "7.6.6.4" "Built-in Method Combination Types")
    ("07_fg" "7.6.7" "Inheritance of Methods")
    ("c_object" "7.7" "The Objects Dictionary")
    ("08_" "8" "Structures")
    ("c_struct" "8.1" "The Structures Dictionary")
    ("09_" "9" "Conditions")
    ("09_a" "9.1" "Condition System Concepts")
    ("09_aa" "9.1.1" "Condition Types")
    ("09_aaa" "9.1.1.1" "Serious Conditions")
    ("09_ab" "9.1.2" "Creating Conditions")
    ("09_aba" "9.1.2.1" "Condition Designators")
    ("09_ac" "9.1.3" "Printing Conditions")
    ("09_aca" "9.1.3.1" "Recommended Style in Condition Reporting")
    ("09_acaa" "9.1.3.1.1"
     "Capitalization and Punctuation in Condition Reports")
    ("09_acab" "9.1.3.1.2" "Leading and Trailing Newlines in Condition Reports")
    ("09_acac" "9.1.3.1.3" "Embedded Newlines in Condition Reports")
    ("09_acad" "9.1.3.1.4" "Note about Tabs in Condition Reports")
    ("09_acae" "9.1.3.1.5"
     "Mentioning Containing Function in Condition Reports")
    ("09_ad" "9.1.4" "Signaling and Handling Conditions")
    ("09_ada" "9.1.4.1" "Signaling")
    ("09_adaa" "9.1.4.1.1" "Resignaling a Condition")
    ("09_adb" "9.1.4.2" "Restarts")
    ("09_adba" "9.1.4.2.1" "Interactive Use of Restarts")
    ("09_adbb" "9.1.4.2.2" "Interfaces to Restarts")
    ("09_adbc" "9.1.4.2.3" "Restart Tests")
    ("09_adbd" "9.1.4.2.4" "Associating a Restart with a Condition")
    ("09_ae" "9.1.5" "Assertions")
    ("09_af" "9.1.6" "Notes about the Condition System's Background")
    ("c_condit" "9.2" "The Conditions Dictionary")
    ("10_" "10" "Symbols")
    ("10_a" "10.1" "Symbol Concepts")
    ("c_symbol" "10.2" "The Symbols Dictionary")
    ("11_" "11" "Packages")
    ("11_a" "11.1" "Package Concepts")
    ("11_aa" "11.1.1" "Introduction to Packages")
    ("11_aaa" "11.1.1.1" "Package Names and Nicknames")
    ("11_aab" "11.1.1.2" "Symbols in a Package")
    ("11_aaba" "11.1.1.2.1" "Internal and External Symbols")
    ("11_aabb" "11.1.1.2.2" "Package Inheritance")
    ("11_aabc" "11.1.1.2.3" "Accessibility of Symbols in a Package")
    ("11_aabd" "11.1.1.2.4" "Locating a Symbol in a Package")
    ("11_aabe" "11.1.1.2.5" "Prevention of Name Conflicts in Packages")
    ("11_ab" "11.1.2" "Standardized Packages")
    ("11_aba" "11.1.2.1" "The COMMON-LISP Package")
    ("11_abaa" "11.1.2.1.1"
     "Constraints on the COMMON-LISP Package for Conforming Implementations")
    ("11_abab" "11.1.2.1.2"
     "Constraints on the COMMON-LISP Package for Conforming Programs")
    ("11_ababa" "11.1.2.1.2.1"
     "Some Exceptions to Constraints on the COMMON-LISP Package for Conforming Programs")
    ("11_abb" "11.1.2.2" "The COMMON-LISP-USER Package")
    ("11_abc" "11.1.2.3" "The KEYWORD Package")
    ("11_abca" "11.1.2.3.1" "Interning a Symbol in the KEYWORD Package")
    ("11_abcb" "11.1.2.3.2" "Notes about The KEYWORD Package")
    ("11_abd" "11.1.2.4" "Implementation-Defined Packages")
    ("c_packag" "11.2" "The Packages Dictionary")
    ("12_" "12" "Numbers")
    ("12_a" "12.1" "Number Concepts")
    ("12_aa" "12.1.1" "Numeric Operations")
    ("12_aaa" "12.1.1.1"
     "Associativity and Commutativity in Numeric Operations")
    ("12_aaaa" "12.1.1.1.1"
     "Examples of Associativity and Commutativity in Numeric Operations")
    ("12_aab" "12.1.1.2" "Contagion in Numeric Operations")
    ("12_aac" "12.1.1.3" "Viewing Integers as Bits and Bytes")
    ("12_aaca" "12.1.1.3.1" "Logical Operations on Integers")
    ("12_aacb" "12.1.1.3.2" "Byte Operations on Integers")
    ("12_ab" "12.1.2" "Implementation-Dependent Numeric Constants")
    ("12_ac" "12.1.3" "Rational Computations")
    ("12_aca" "12.1.3.1" "Rule of Unbounded Rational Precision")
    ("12_acb" "12.1.3.2" "Rule of Canonical Representation for Rationals")
    ("12_acc" "12.1.3.3" "Rule of Float Substitutability")
    ("12_ad" "12.1.4" "Floating-point Computations")
    ("12_ada" "12.1.4.1" "Rule of Float and Rational Contagion")
    ("12_adaa" "12.1.4.1.1" "Examples of Rule of Float and Rational Contagion")
    ("12_adb" "12.1.4.2" "Rule of Float Approximation")
    ("12_adc" "12.1.4.3" "Rule of Float Underflow and Overflow")
    ("12_add" "12.1.4.4" "Rule of Float Precision Contagion")
    ("12_ae" "12.1.5" "Complex Computations")
    ("12_aea" "12.1.5.1" "Rule of Complex Substitutability")
    ("12_aeb" "12.1.5.2" "Rule of Complex Contagion")
    ("12_aec" "12.1.5.3"
     "Rule of Canonical Representation for Complex Rationals")
    ("12_aeca" "12.1.5.3.1"
     "Examples of Rule of Canonical Representation for Complex Rationals")
    ("12_aed" "12.1.5.4" "Principal Values and Branch Cuts")
    ("12_af" "12.1.6" "Interval Designators")
    ("12_ag" "12.1.7" "Random-State Operations")
    ("c_number" "12.2" "The Numbers Dictionary")
    ("13_" "13" "Characters")
    ("13_a" "13.1" "Character Concepts")
    ("13_aa" "13.1.1" "Introduction to Characters")
    ("13_ab" "13.1.2" "Introduction to Scripts and Repertoires")
    ("13_aba" "13.1.2.1" "Character Scripts")
    ("13_abb" "13.1.2.2" "Character Repertoires")
    ("13_ac" "13.1.3" "Character Attributes")
    ("13_ad" "13.1.4" "Character Categories")
    ("13_ada" "13.1.4.1" "Graphic Characters")
    ("13_adb" "13.1.4.2" "Alphabetic Characters")
    ("13_adc" "13.1.4.3" "Characters With Case")
    ("13_adca" "13.1.4.3.1" "Uppercase Characters")
    ("13_adcb" "13.1.4.3.2" "Lowercase Characters")
    ("13_adcc" "13.1.4.3.3" "Corresponding Characters in the Other Case")
    ("13_adcd" "13.1.4.3.4" "Case of Implementation-Defined Characters")
    ("13_add" "13.1.4.4" "Numeric Characters")
    ("13_ade" "13.1.4.5" "Alphanumeric Characters")
    ("13_adf" "13.1.4.6" "Digits in a Radix")
    ("13_ae" "13.1.5" "Identity of Characters")
    ("13_af" "13.1.6" "Ordering of Characters")
    ("13_ag" "13.1.7" "Character Names")
    ("13_ah" "13.1.8" "Treatment of Newline during Input and Output")
    ("13_ai" "13.1.9" "Character Encodings")
    ("13_aj" "13.1.10" "Documentation of Implementation-Defined Scripts")
    ("c_charac" "13.2" "The Characters Dictionary")
    ("14_" "14" "Conses")
    ("14_a" "14.1" "Cons Concepts")
    ("14_aa" "14.1.1" "Conses as Trees")
    ("14_aaa" "14.1.1.1"
     "General Restrictions on Parameters that must be Trees")
    ("14_ab" "14.1.2" "Conses as Lists")
    ("14_aba" "14.1.2.1" "Lists as Association Lists")
    ("14_abb" "14.1.2.2" "Lists as Sets")
    ("14_abc" "14.1.2.3"
     "General Restrictions on Parameters that must be Lists")
    ("c_conses" "14.2" "The Conses Dictionary")
    ("15_" "15" "Arrays")
    ("15_a" "15.1" "Array Concepts")
    ("15_aa" "15.1.1" "Array Elements")
    ("15_aaa" "15.1.1.1" "Array Indices")
    ("15_aab" "15.1.1.2" "Array Dimensions")
    ("15_aaba" "15.1.1.2.1"
     "Implementation Limits on Individual Array Dimensions")
    ("15_aac" "15.1.1.3" "Array Rank")
    ("15_aaca" "15.1.1.3.1" "Vectors")
    ("15_aacaa" "15.1.1.3.1.1" "Fill Pointers")
    ("15_aacb" "15.1.1.3.2" "Multidimensional Arrays")
    ("15_aacba" "15.1.1.3.2.1" "Storage Layout for Multidimensional Arrays")
    ("15_aacbb" "15.1.1.3.2.2" "Implementation Limits on Array Rank")
    ("15_ab" "15.1.2" "Specialized Arrays")
    ("15_aba" "15.1.2.1" "Array Upgrading")
    ("15_abb" "15.1.2.2" "Required Kinds of Specialized Arrays")
    ("c_arrays" "15.2" "The Arrays Dictionary")
    ("16_" "16" "Strings")
    ("16_a" "16.1" "String Concepts")
    ("16_aa" "16.1.1" "Implications of Strings Being Arrays")
    ("16_ab" "16.1.2" "Subtypes of STRING")
    ("c_string" "16.2" "The Strings Dictionary")
    ("17_" "17" "Sequences")
    ("17_a" "17.1" "Sequence Concepts")
    ("17_aa" "17.1.1"
     "General Restrictions on Parameters that must be Sequences")
    ("17_b" "17.2" "Rules about Test Functions")
    ("17_ba" "17.2.1" "Satisfying a Two-Argument Test")
    ("17_baa" "17.2.1.1" "Examples of Satisfying a Two-Argument Test")
    ("17_bb" "17.2.2" "Satisfying a One-Argument Test")
    ("17_bba" "17.2.2.1" "Examples of Satisfying a One-Argument Test")
    ("c_sequen" "17.3" "The Sequences Dictionary")
    ("18_" "18" "Hash Tables")
    ("18_a" "18.1" "Hash Table Concepts")
    ("18_aa" "18.1.1" "Hash-Table Operations")
    ("18_ab" "18.1.2" "Modifying Hash Table Keys")
    ("18_aba" "18.1.2.1"
     "Visible Modification of Objects with respect to EQ and EQL")
    ("18_abb" "18.1.2.2"
     "Visible Modification of Objects with respect to EQUAL")
    ("18_abba" "18.1.2.2.1"
     "Visible Modification of Conses with respect to EQUAL")
    ("18_abbb" "18.1.2.2.2"
     "Visible Modification of Bit Vectors and Strings with respect to EQUAL")
    ("18_abc" "18.1.2.3"
     "Visible Modification of Objects with respect to EQUALP")
    ("18_abca" "18.1.2.3.1"
     "Visible Modification of Structures with respect to EQUALP")
    ("18_abcb" "18.1.2.3.2"
     "Visible Modification of Arrays with respect to EQUALP")
    ("18_abcc" "18.1.2.3.3"
     "Visible Modification of Hash Tables with respect to EQUALP")
    ("18_abd" "18.1.2.4" "Visible Modifications by Language Extensions")
    ("c_hash_t" "18.2" "The Hash Tables Dictionary")
    ("19_" "19" "Filenames")
    ("19_a" "19.1" "Overview of Filenames")
    ("19_aa" "19.1.1" "Namestrings as Filenames")
    ("19_ab" "19.1.2" "Pathnames as Filenames")
    ("19_ac" "19.1.3" "Parsing Namestrings Into Pathnames")
    ("19_b" "19.2" "Pathnames")
    ("19_ba" "19.2.1" "Pathname Components")
    ("19_baa" "19.2.1.1" "The Pathname Host Component")
    ("19_bab" "19.2.1.2" "The Pathname Device Component")
    ("19_bac" "19.2.1.3" "The Pathname Directory Component")
    ("19_bad" "19.2.1.4" "The Pathname Name Component")
    ("19_bae" "19.2.1.5" "The Pathname Type Component")
    ("19_baf" "19.2.1.6" "The Pathname Version Component")
    ("19_bb" "19.2.2" "Interpreting Pathname Component Values")
    ("19_bba" "19.2.2.1" "Strings in Component Values")
    ("19_bbaa" "19.2.2.1.1" "Special Characters in Pathname Components")
    ("19_bbab" "19.2.2.1.2" "Case in Pathname Components")
    ("19_bbaba" "19.2.2.1.2.1" "Local Case in Pathname Components")
    ("19_bbabb" "19.2.2.1.2.2" "Common Case in Pathname Components")
    ("19_bbb" "19.2.2.2" "Special Pathname Component Values")
    ("19_bbba" "19.2.2.2.1" "NIL as a Component Value")
    ("19_bbbb" "19.2.2.2.2" ":WILD as a Component Value")
    ("19_bbbc" "19.2.2.2.3" ":UNSPECIFIC as a Component Value")
    ("19_bbbca" "19.2.2.2.3.1"
     "Relation between component values NIL and :UNSPECIFIC")
    ("19_bbc" "19.2.2.3" "Restrictions on Wildcard Pathnames")
    ("19_bbd" "19.2.2.4" "Restrictions on Examining Pathname Components")
    ("19_bbda" "19.2.2.4.1"
     "Restrictions on Examining a Pathname Host Component")
    ("19_bbdb" "19.2.2.4.2"
     "Restrictions on Examining a Pathname Device Component")
    ("19_bbdc" "19.2.2.4.3"
     "Restrictions on Examining a Pathname Directory Component")
    ("19_bbdca" "19.2.2.4.3.1"
     "Directory Components in Non-Hierarchical File Systems")
    ("19_bbdd" "19.2.2.4.4"
     "Restrictions on Examining a Pathname Name Component")
    ("19_bbde" "19.2.2.4.5"
     "Restrictions on Examining a Pathname Type Component")
    ("19_bbdf" "19.2.2.4.6"
     "Restrictions on Examining a Pathname Version Component")
    ("19_bbdg" "19.2.2.4.7" "Notes about the Pathname Version Component")
    ("19_bbe" "19.2.2.5" "Restrictions on Constructing Pathnames")
    ("19_bc" "19.2.3" "Merging Pathnames")
    ("19_bca" "19.2.3.1" "Examples of Merging Pathnames")
    ("19_c" "19.3" "Logical Pathnames")
    ("19_ca" "19.3.1" "Syntax of Logical Pathname Namestrings")
    ("19_caa" "19.3.1.1"
     "Additional Information about Parsing Logical Pathname Namestrings")
    ("19_caaa" "19.3.1.1.1" "The Host part of a Logical Pathname Namestring")
    ("19_caab" "19.3.1.1.2" "The Device part of a Logical Pathname Namestring")
    ("19_caac" "19.3.1.1.3"
     "The Directory part of a Logical Pathname Namestring")
    ("19_caad" "19.3.1.1.4" "The Type part of a Logical Pathname Namestring")
    ("19_caae" "19.3.1.1.5" "The Version part of a Logical Pathname Namestring")
    ("19_caaf" "19.3.1.1.6" "Wildcard Words in a Logical Pathname Namestring")
    ("19_caag" "19.3.1.1.7"
     "Lowercase Letters in a Logical Pathname Namestring")
    ("19_caah" "19.3.1.1.8" "Other Syntax in a Logical Pathname Namestring")
    ("19_cb" "19.3.2" "Logical Pathname Components")
    ("19_cba" "19.3.2.1" "Unspecific Components of a Logical Pathname")
    ("19_cbb" "19.3.2.2" "Null Strings as Components of a Logical Pathname")
    ("c_filena" "19.4" "The Filenames Dictionary")
    ("20_" "20" "Files")
    ("20_a" "20.1" "File System Concepts")
    ("20_aa" "20.1.1" "Coercion of Streams to Pathnames")
    ("20_ab" "20.1.2" "File Operations on Open and Closed Streams")
    ("20_ac" "20.1.3" "Truenames")
    ("20_aca" "20.1.3.1" "Examples of Truenames")
    ("c_files" "20.2" "The Files Dictionary")
    ("21_" "21" "Streams")
    ("21_a" "21.1" "Stream Concepts")
    ("21_aa" "21.1.1" "Introduction to Streams")
    ("21_aaa" "21.1.1.1" "Abstract Classifications of Streams")
    ("21_aaaa" "21.1.1.1.1" "Input, Output, and Bidirectional Streams")
    ("21_aaab" "21.1.1.1.2" "Open and Closed Streams")
    ("21_aaac" "21.1.1.1.3" "Interactive Streams")
    ("21_aab" "21.1.1.2" "Abstract Classifications of Streams")
    ("21_aaba" "21.1.1.2.1" "File Streams")
    ("21_aac" "21.1.1.3" "Other Subclasses of Stream")
    ("21_ab" "21.1.2" "Stream Variables")
    ("21_ac" "21.1.3" "Stream Arguments to Standardized Functions")
    ("21_ad" "21.1.4" "Restrictions on Composite Streams")
    ("c_stream" "21.2" "The Streams Dictionary")
    ("22_" "22" "Printer")
    ("22_a" "22.1" "The Lisp Printer")
    ("22_aa" "22.1.1" "Overview of The Lisp Printer")
    ("22_aaa" "22.1.1.1" "Multiple Possible Textual Representations")
    ("22_aaaa" "22.1.1.1.1" "Printer Escaping")
    ("22_ab" "22.1.2" "Printer Dispatching")
    ("22_ac" "22.1.3" "Default Print-Object Methods")
    ("22_aca" "22.1.3.1" "Printing Numbers")
    ("22_acaa" "22.1.3.1.1" "Printing Integers")
    ("22_acab" "22.1.3.1.2" "Printing Ratios")
    ("22_acac" "22.1.3.1.3" "Printing Floats")
    ("22_acad" "22.1.3.1.4" "Printing Complexes")
    ("22_acae" "22.1.3.1.5" "Note about Printing Numbers")
    ("22_acb" "22.1.3.2" "Printing Characters")
    ("22_acc" "22.1.3.3" "Printing Symbols")
    ("22_acca" "22.1.3.3.1" "Package Prefixes for Symbols")
    ("22_accb" "22.1.3.3.2" "Effect of Readtable Case on the Lisp Printer")
    ("22_accba" "22.1.3.3.2.1"
     "Examples of Effect of Readtable Case on the Lisp Printer")
    ("22_acd" "22.1.3.4" "Printing Strings")
    ("22_ace" "22.1.3.5" "Printing Lists and Conses")
    ("22_acf" "22.1.3.6" "Printing Bit Vectors")
    ("22_acg" "22.1.3.7" "Printing Other Vectors")
    ("22_ach" "22.1.3.8" "Printing Other Arrays")
    ("22_aci" "22.1.3.9" "Examples of Printing Arrays")
    ("22_acj" "22.1.3.10" "Printing Random States")
    ("22_ack" "22.1.3.11" "Printing Pathnames")
    ("22_acl" "22.1.3.12" "Printing Structures")
    ("22_acm" "22.1.3.13" "Printing Other Objects")
    ("22_ad" "22.1.4" "Examples of Printer Behavior")
    ("22_b" "22.2" "The Lisp Pretty Printer")
    ("22_ba" "22.2.1" "Pretty Printer Concepts")
    ("22_baa" "22.2.1.1" "Dynamic Control of the Arrangement of Output")
    ("22_bab" "22.2.1.2" "Format Directive Interface")
    ("22_bac" "22.2.1.3" "Compiling Format Strings")
    ("22_bad" "22.2.1.4" "Pretty Print Dispatch Tables")
    ("22_bae" "22.2.1.5" "Pretty Printer Margins")
    ("22_bb" "22.2.2" "Examples of using the Pretty Printer")
    ("22_bc" "22.2.3" "Notes about the Pretty Printer's Background")
    ("22_c" "22.3" "Formatted Output")
    ("22_ca" "22.3.1" "FORMAT Basic Output")
    ("22_caa" "22.3.1.1" "Tilde C: Character" :format-directive "~C")
    ("22_cab" "22.3.1.2" "Tilde Percent: Newline" :format-directive "~%")
    ("22_cac" "22.3.1.3" "Tilde Ampersand: Fresh-Line" :format-directive "~&")
    ("22_cad" "22.3.1.4" "Tilde Vertical-Bar: Page" :format-directive "~|")
    ("22_cae" "22.3.1.5" "Tilde Tilde: Tilde" :format-directive "~~")
    ("22_cb" "22.3.2" "FORMAT Radix Control")
    ("22_cba" "22.3.2.1" "Tilde R: Radix" :format-directive "~R")
    ("22_cbb" "22.3.2.2" "Tilde D: Decimal" :format-directive "~D")
    ("22_cbc" "22.3.2.3" "Tilde B: Binary" :format-directive "~B")
    ("22_cbd" "22.3.2.4" "Tilde O: Octal" :format-directive "~O")
    ("22_cbe" "22.3.2.5" "Tilde X: Hexadecimal" :format-directive "~X")
    ("22_cc" "22.3.3" "FORMAT Floating-Point Printers")
    ("22_cca" "22.3.3.1" "Tilde F: Fixed-Format Floating-Point"
     :format-directive "~F")
    ("22_ccb" "22.3.3.2" "Tilde E: Exponential Floating-Point"
     :format-directive "~E")
    ("22_ccc" "22.3.3.3" "Tilde G: General Floating-Point"
     :format-directive "~G")
    ("22_ccd" "22.3.3.4" "Tilde Dollarsign: Monetary Floating-Point"
     :format-directive "~$")
    ("22_cd" "22.3.4" "FORMAT Printer Operations")
    ("22_cda" "22.3.4.1" "Tilde A: Aesthetic" :format-directive "~A")
    ("22_cdb" "22.3.4.2" "Tilde S: Standard" :format-directive "~S")
    ("22_cdc" "22.3.4.3" "Tilde W: Write" :format-directive "~W")
    ("22_ce" "22.3.5" "FORMAT Pretty Printer Operations")
    ("22_cea" "22.3.5.1" "Tilde Underscore: Conditional Newline"
     :format-directive "~_")
    ("22_ceb" "22.3.5.2" "Tilde Less-Than-Sign: Logical Block"
     :format-directive "~<" :format-directive "~:>")
    ("22_cec" "22.3.5.3" "Tilde I: Indent" :format-directive "~I")
    ("22_ced" "22.3.5.4" "Tilde Slash: Call Function" :format-directive "~/")
    ("22_cf" "22.3.6" "FORMAT Layout Control")
    ("22_cfa" "22.3.6.1" "Tilde T: Tabulate" :format-directive "~T")
    ("22_cfb" "22.3.6.2" "Tilde Less-Than-Sign: Justification"
     :format-directive "~< Justification")
    ("22_cfc" "22.3.6.3" "Tilde Greater-Than-Sign: End of Justification"
     :format-directive "~>")
    ("22_cg" "22.3.7" "FORMAT Control-Flow Operations")
    ("22_cga" "22.3.7.1" "Tilde Asterisk: Go-To" :format-directive "~*")
    ("22_cgb" "22.3.7.2" "Tilde Left-Bracket: Conditional Expression"
     :format-directive "~[")
    ("22_cgc" "22.3.7.3" "Tilde Right-Bracket: End of Conditional Expression"
     :format-directive "~]")
    ("22_cgd" "22.3.7.4" "Tilde Left-Brace: Iteration" :format-directive "~{")
    ("22_cge" "22.3.7.5" "Tilde Right-Brace: End of Iteration"
     :format-directive "~}")
    ("22_cgf" "22.3.7.6" "Tilde Question-Mark: Recursive Processing"
     :format-directive "~?")
    ("22_ch" "22.3.8" "FORMAT Miscellaneous Operations")
    ("22_cha" "22.3.8.1" "Tilde Left-Paren: Case Conversion"
     :format-directive "~(")
    ("22_chb" "22.3.8.2" "Tilde Right-Paren: End of Case Conversion"
     :format-directive "~)")
    ("22_chc" "22.3.8.3" "Tilde P: Plural" :format-directive "~P")
    ("22_ci" "22.3.9" "FORMAT Miscellaneous Pseudo-Operations")
    ("22_cia" "22.3.9.1" "Tilde Semicolon: Clause Separator"
     :format-directive "~;")
    ("22_cib" "22.3.9.2" "Tilde Circumflex: Escape Upward"
     :format-directive "~^")
    ("22_cic" "22.3.9.3" "Tilde Newline: Ignored Newline"
     :format-directive "~Newline")
    ("22_cj" "22.3.10" "Additional Information about FORMAT Operations")
    ("22_cja" "22.3.10.1" "Nesting of FORMAT Operations")
    ("22_cjb" "22.3.10.2" "Missing and Additional FORMAT Arguments")
    ("22_cjc" "22.3.10.3" "Additional FORMAT Parameters")
    ("22_cjd" "22.3.10.4" "Undefined FORMAT Modifier Combinations")
    ("22_ck" "22.3.11" "Examples of FORMAT")
    ("22_cl" "22.3.12" "Notes about FORMAT")
    ("c_printe" "22.4" "The Printer Dictionary")
    ("23_" "23" "Reader")
    ("23_a" "23.1" "Reader Concepts")
    ("23_aa" "23.1.1" "Dynamic Control of the Lisp Reader")
    ("23_ab" "23.1.2" "Effect of Readtable Case on the Lisp Reader")
    ("23_aba" "23.1.2.1"
     "Examples of Effect of Readtable Case on the Lisp Reader")
    ("23_ac" "23.1.3" "Argument Conventions of Some Reader Functions")
    ("23_aca" "23.1.3.1" "The EOF-ERROR-P argument")
    ("23_acb" "23.1.3.2" "The RECURSIVE-P argument")
    ("c_reader" "23.2" "The Reader Dictionary")
    ("24_" "24" "System Construction")
    ("24_a" "24.1" "System Construction Concepts")
    ("24_aa" "24.1.1" "Loading")
    ("24_ab" "24.1.2" "Features")
    ("24_aba" "24.1.2.1" "Feature Expressions")
    ("24_abaa" "24.1.2.1.1" "Examples of Feature Expressions")
    ("c_system" "24.2" "The System Construction Dictionary")
    ("25_" "25" "Environment")
    ("25_a" "25.1" "The External Environment")
    ("25_aa" "25.1.1" "Top level loop")
    ("25_ab" "25.1.2" "Debugging Utilities")
    ("25_ac" "25.1.3" "Environment Inquiry")
    ("25_ad" "25.1.4" "Time")
    ("25_ada" "25.1.4.1" "Decoded Time")
    ("25_adb" "25.1.4.2" "Universal Time")
    ("25_adc" "25.1.4.3" "Internal Time")
    ("25_add" "25.1.4.4" "Seconds")
    ("c_enviro" "25.2" "The Environment Dictionary")
    ("26_" "26" "Glossary")
    ("26_a" "26.1" "Glossary")
    ("27_" "A" "Appendix")
    ("27_a" "A.1" "Removed Language Features")
    ("27_aa" "A.1.1" "Requirements for removed and deprecated features")
    ("27_ab" "A.1.2" "Removed Types")
    ("27_ac" "A.1.3" "Removed Operators")
    ("27_ad" "A.1.4" "Removed Argument Conventions")
    ("27_ae" "A.1.5" "Removed Variables")
    ("27_af" "A.1.6" "Removed Reader Syntax")
    ("27_ag" "A.1.7" "Packages No Longer Required")
    ;; KLUDGE: List the LAMBDA "symbol" page as a section.
    ("s_lambda" "Lambda Symbol" "Lambda Symbol")))

(defun parse-hyperspec-section-number (section-number)
  (declare (type (or string null) section-number))
  (let ((list (uiop/utility:split-string section-number :separator '(#\.))))
    (mapcar (lambda (x)
              (cond ((null x) 0)
                    ((equal x "A") 1000000)
                    ((equal x "Lambda Symbol") 1000001)
                    (t (parse-integer x))))
            list)))

(defun hyperspec-section-number< (sn1 sn2)
  (let ((sn1 (parse-hyperspec-section-number sn1))
        (sn2 (parse-hyperspec-section-number sn2)))
    (or (< (length sn1) (length sn2))
        (and (= (length sn1) (length sn2))
             (loop for c1 in sn1
                   for c2 in sn2
                   when (/= c1 c2)
                     do (return (< c1 c2)))))))

;;; A breadth-first listing of sections.
(defparameter *sorted-hyperspec-sections*
  (sort (copy-seq *hyperspec-sections*) #'hyperspec-section-number<
        :key #'second))

(defun make-hyperspec-section-map ()
  ;; EQUALP for case-insensitive comparisons. The filenames are all
  ;; lowercase, so they are not a problem.
  (let ((ht (make-hash-table :test #'equalp)))
    (loop for entry in *hyperspec-sections*
          do (destructuring-bind (clhs-filename id title
                                  &rest alias-kinds-and-aliases)
                 entry
               (let* ((aliases (loop for (kind alias*)
                                       on alias-kinds-and-aliases
                                     by #'cddr
                                     do (assert (keywordp kind))
                                     append (ensure-list alias*)))
                      (value (list* id clhs-filename title aliases)))
                 (dolist (key (cons id aliases))
                   (setf (gethash key ht) value)))))
    ht))

;;; The values are (SECTION-ID CLHS-FILENAME TITLE &REST ALIASES) and
;;; each element of a value except for TITLE is a key that's mapped to
;;; that value.
(defparameter *hyperspec-section-map* (make-hyperspec-section-map))

(defun list-hyperspec-section-aliases (kind)
  (loop for entry in *hyperspec-sections*
        nconc (loop for (kind-1 alias*) on (nthcdr 3 entry) by #'cddr
                    when (eq kind-1 kind)
                      append (ensure-list alias*))))

(defparameter *hyperspec-format-directive-aliases*
  (list-hyperspec-section-aliases :format-directive))

(defparameter *hyperspec-reader-macro-char-aliases*
  (list-hyperspec-section-aliases :reader-macro-char))

;;; Return the first section in *SORTED-HYPERSPEC-SECTIONS* whose
;;; title contains STRING.
(defun find-hyperspec-section (string &optional (match :word-prefix))
  (let ((word-prefix-pattern (when (eq match :word-prefix)
                               (format nil " ~A" string))))
    (find-if (lambda (entry)
               (let ((title (third entry)))
                 (if word-prefix-pattern
                     (or (starts-with-subseq string title :test #'char-equal)
                         (search word-prefix-pattern title :test #'char-equal))
                     (string-equal string title))))
             *sorted-hyperspec-sections*)))

;;; Return the title and a list of aliases as the second value.
(defun find-hyperspec-section-title (id)
  (let ((entry (gethash id *hyperspec-section-map*)))
    (values (third entry) (nthcdr 3 entry))))

;;; :MATCH-TITLE :EXACT does case-insensitive exact matching.
;;; :MATCH-TITLE :WORD-PREFIX does case-insensitive matching of word
;;; prefixes.
(defun find-hyperspec-section-id (string &key (match-title :word-prefix))
  (let ((string (squeeze-whitespace string)))
    (or (first (gethash string *hyperspec-section-map*))
        (second (and match-title
                     (find-hyperspec-section string match-title))))))

(defun find-hyperspec-section-url
    (string hyperspec-root &key (match-title :word-prefix))
  (let* ((string (squeeze-whitespace string))
         (map-entry (gethash string *hyperspec-section-map*)))
    (if map-entry
        (hyperspec-link hyperspec-root
                        (format nil "Body/~A.htm" (second map-entry))
                        (section-id-to-metaspec-filename (first map-entry)))
        (let ((sorted-entry (and match-title
                                 (find-hyperspec-section string match-title))))
          (when sorted-entry
            (hyperspec-link hyperspec-root
                            (format nil "Body/~A.htm" (first sorted-entry))
                            (section-id-to-metaspec-filename
                             (second sorted-entry))))))))

(defun section-id-to-metaspec-filename (id)
  (if (string= id "Lambda Symbol")
      "a_lambda.html"
      (let ((pos (position #\. id)))
        (if pos
            ;; 1.2.3 -> chap-1.html#sec_1_2_3
            (format nil "chap-~A.html#sec_~A" (subseq id 0 pos)
                    (substitute #\_ #\. id))
            ;; 1 -> chap-1.html
            (format nil "chap-~A.html" id)))))


;;;; Low-level interface to HyperSpec glossary entries

(defparameter *hyperspec-glossary-entries*
  ;; TITLE
  '("()"
    "absolute" "absolute" "access" "accessibility" "accessible" "accessor"
    "active" "actual adjustability" "actual argument"
    "actual array element type" "actual complex part type" "actual parameter"
    "actually adjustable" "adjustability" "adjustable" "after method" "alist"
    "alphabetic" "alphanumeric" "ampersand" "anonymous"
    "apparently uninterned" "applicable" "applicable handler"
    "applicable method" "applicable restart" "apply" "argument"
    "argument evaluation order" "argument precedence order" "around method"
    "array" "array element type" "array total size" "assign"
    "association list" "asterisk" "at-sign" "atom" "atomic"
    "atomic type specifier" "attribute" "aux variable" "auxiliary method"
    "backquote" "backslash" "base character" "base string" "before method"
    "bidirectional" "binary" "bind" "binding" "bit" "bit array" "bit vector"
    "bit-wise logical operation specifier" "block" "block tag"
    "boa lambda list" "body parameter" "boolean" "boolean equivalent" "bound"
    "bound declaration" "bounded" "bounding index"
    "bounding index designator" "break loop" "broadcast stream"
    "built-in class" "built-in type" "byte" "byte specifier"
    "cadr" "call" "captured initialization form" "car" "case"
    "case sensitivity mode" "catch" "catch tag" "cddr" "cdr" "cell"
    "character" "character code" "character designator" "circular"
    "circular list" "class" "class designator" "class precedence list"
    "close" "closed" "closure" "coalesce" "code" "coerce" "colon" "comma"
    "compilation" "compilation environment" "compilation unit" "compile"
    "compile time" "compile-time definition" "compiled code" "compiled file"
    "compiled function" "compiler" "compiler macro"
    "compiler macro expansion" "compiler macro form"
    "compiler macro function" "complex" "complex float" "complex part type"
    "complex rational" "complex single float" "composite stream"
    "compound form" "compound type specifier" "concatenated stream"
    "condition" "condition designator" "condition handler"
    "condition reporter" "conditional newline" "conformance"
    "conforming code" "conforming implementation" "conforming processor"
    "conforming program" "congruent" "cons" "constant" "constant form"
    "constant object" "constant variable" "constituent" "constituent trait"
    "constructed stream" "contagion" "continuable" "control form" "copy"
    "correctable" "current input base" "current logical block"
    "current output base" "current package" "current pprint dispatch table"
    "current random state" "current readtable"
    "data type" "debug I/O" "debugger" "declaration" "declaration identifier"
    "declaration specifier" "declare" "decline" "decoded time"
    "default method" "defaulted initialization argument list"
    "define-method-combination arguments lambda list"
    "define-modify-macro lambda list" "defined name" "defining form"
    "defsetf lambda list" "deftype lambda list" "denormalized"
    "derived type" "derived type specifier" "designator" "destructive"
    "destructuring lambda list" "different" "digit" "dimension"
    "direct instance" "direct subclass" "direct superclass" "disestablish"
    "disjoint" "dispatching macro character" "displaced array" "distinct"
    "documentation string" "dot" "dotted list" "dotted pair" "double float"
    "double-quote" "dynamic binding" "dynamic environment" "dynamic extent"
    "dynamic scope" "dynamic variable"
    "echo stream" "effective method" "element" "element type" "em"
    "empty list" "empty type" "end of file" "environment"
    "environment object" "environment parameter" "error" "error output"
    "escape" "establish" "evaluate" "evaluation" "evaluation environment"
    "execute" "execution time" "exhaustive partition" "exhaustive union"
    "exit point" "explicit return" "explicit use" "exponent marker" "export"
    "exported" "expressed adjustability" "expressed array element type"
    "expressed complex part type" "expression" "expressly adjustable"
    "extended character" "extended function designator"
    "extended lambda list" "extension" "extent" "external file format"
    "external file format designator" "external symbol"
    "externalizable object"
    "false" "fbound" "feature" "feature expression" "features list" "file"
    "file compiler" "file position" "file position designator" "file stream"
    "file system" "filename" "fill pointer" "finite" "fixnum" "float"
    "for-value" "form" "formal argument" "formal parameter" "format"
    "format argument" "format control" "format directive" "format string"
    "free declaration" "fresh" "freshline" "funbound" "function"
    "function block name" "function cell" "function designator"
    "function form" "function name" "functional evaluation"
    "functional value" "further compilation"
    "general" "generalized boolean" "generalized instance"
    "generalized reference" "generalized synonym stream" "generic function"
    "generic function lambda list" "gensym" "global declaration"
    "global environment" "global variable" "glyph" "go" "go point" "go tag"
    "graphic"
    "handle" "handler" "hash table" "home package"
    "I/O customization variable" "identical" "identifier" "immutable"
    "implementation" "implementation limit" "implementation-defined"
    "implementation-dependent" "implementation-independent" "implicit block"
    "implicit compilation" "implicit progn" "implicit tagbody" "import"
    "improper list" "inaccessible" "indefinite extent" "indefinite scope"
    "indicator" "indirect instance" "inherit" "initial pprint dispatch table"
    "initial readtable" "initialization argument list" "initialization form"
    "input" "instance" "integer" "interactive stream" "intern"
    "internal symbol" "internal time" "internal time unit" "interned"
    "interpreted function" "interpreted implementation" "interval designator"
    "invalid" "iteration form" "iteration variable"
    "key" "keyword" "keyword parameter" "keyword/value pair"
    "lambda combination" "lambda expression" "lambda form" "lambda list"
    "lambda list keyword" "lambda variable" "leaf" "leap seconds"
    "left-parenthesis" "length" "lexical binding" "lexical closure"
    "lexical environment" "lexical scope" "lexical variable" "Lisp image"
    "Lisp printer" "Lisp read-eval-print loop" "Lisp reader" "list"
    "list designator" "list structure" "literal" "load" "load time"
    "load time value" "loader" "local declaration" "local precedence order"
    "local slot" "logical block" "logical host" "logical host designator"
    "logical pathname" "long float" "loop keyword" "lowercase"
    "macro" "macro character" "macro expansion" "macro form" "macro function"
    "macro lambda list" "macro name" "macroexpand hook" "mapping" "metaclass"
    "Metaobject Protocol" "method" "method combination" "method-defining form"
    "method-defining operator" "minimal compilation" "modified lambda list"
    "most recent" "multiple escape" "multiple values"
    "name" "named constant" "namespace" "namestring" "newline" "next method"
    "nickname" "nil" "non-atomic" "non-constant variable" "non-correctable"
    "non-empty" "non-generic function" "non-graphic" "non-list"
    "non-local exit" "non-nil" "non-null lexical environment" "non-simple"
    "non-terminating" "non-top-level form" "normal return" "normalized"
    "null" "null lexical environment" "number" "numeric"
    "object" "object-traversing" "open" "operator" "optimize quality"
    "optional parameter" "ordinary function" "ordinary lambda list"
    "otherwise inaccessible part" "output"
    "package" "package cell" "package designator" "package marker"
    "package prefix" "package registry" "pairwise" "parallel" "parameter"
    "parameter specializer" "parameter specializer name" "pathname"
    "pathname designator" "physical pathname" "place" "plist" "portable"
    "potential copy" "potential number" "pprint dispatch table" "predicate"
    "present" "pretty print" "pretty printer" "pretty printing stream"
    "primary method" "primary value" "principal" "print name"
    "printer control variable" "printer escaping" "printing" "process"
    "processor" "proclaim" "proclamation" "prog tag" "program" "programmer"
    "programmer code" "proper list" "proper name" "proper sequence"
    "proper subtype" "property" "property indicator" "property list"
    "property value" "purports to conform"
    "qualified method" "qualifier" "query I/O" "quoted object"
    "radix" "random state" "rank" "ratio" "ratio marker" "rational" "read"
    "readably" "reader" "reader macro" "reader macro function" "readtable"
    "readtable case" "readtable designator" "recognizable subtype" "reference"
    "registered package" "relative" "repertoire" "report" "report message"
    "required parameter" "rest list" "rest parameter" "restart"
    "restart designator" "restart function" "return" "return value"
    "right-parenthesis" "run time" "run-time compiler" "run-time definition"
    "run-time environment"
    "safe" "safe call" "same" "satisfy the test" "scope" "script"
    "secondary value" "section" "self-evaluating object" "semi-standard"
    "semicolon" "sequence" "sequence function" "sequential" "sequentially"
    "serious condition" "session" "set" "setf expander" "setf expansion"
    "setf function" "setf function name" "shadow" "shadowing symbol"
    "shadowing symbols list" "shared slot" "sharpsign" "short float" "sign"
    "signal" "signature" "similar" "similarity" "simple" "simple array"
    "simple bit array" "simple bit vector" "simple condition"
    "simple general vector" "simple string" "simple vector" "single escape"
    "single float" "single-quote" "singleton" "situation" "slash" "slot"
    "slot specifier" "source code" "source file" "space" "special form"
    "special operator" "special variable" "specialize" "specialized"
    "specialized lambda list" "spreadable argument list designator"
    "stack allocate" "stack-allocated" "standard character" "standard class"
    "standard generic function" "standard input" "standard method combination"
    "standard object" "standard output" "standard pprint dispatch table"
    "standard readtable" "standard syntax" "standardized" "startup environment"
    "step" "stream" "stream associated with a file" "stream designator"
    "stream element type" "stream variable" "stream variable designator"
    "string" "string designator" "string equal" "string stream" "structure"
    "structure class" "structure name" "style warning" "subclass"
    "subexpression" "subform" "subrepertoire" "subtype" "superclass"
    "supertype" "supplied-p parameter" "symbol" "symbol macro" "synonym stream"
    "synonym stream symbol" "syntax type" "system class" "system code"
    "t" "tag" "tail" "target" "terminal I/O" "terminating" "tertiary value"
    "throw" "tilde" "time" "time zone" "token" "top level form" "trace output"
    "tree" "tree structure" "true" "truename" "two-way stream" "type"
    "type declaration" "type equivalent" "type expand" "type specifier"
    "unbound" "unbound variable" "undefined function" "unintern" "uninterned"
    "universal time" "unqualified method" "unregistered package" "unsafe"
    "unsafe call" "upgrade" "upgraded array element type"
    "upgraded complex part type" "uppercase" "use" "use list" "user"
    "valid array dimension" "valid array index" "valid array row-major index"
    "valid fill pointer" "valid logical pathname host" "valid pathname device"
    "valid pathname directory" "valid pathname host" "valid pathname name"
    "valid pathname type" "valid pathname version"
    "valid physical pathname host" "valid sequence index" "value" "value cell"
    "variable" "vector" "vertical-bar"
    "whitespace" "wild" "write" "writer"
    "yield"))

(defun make-hyperspec-glossary-entry-map ()
  (let ((ht (make-hash-table :test #'equalp)))
    (loop for title in *hyperspec-glossary-entries*
          do (setf (gethash title ht)
                   (list title
                         (format nil "Body/26_glo_~A.htm#~A"
                                 (hyperspec-glossary-entry-filename-part title)
                                 (hyperspec-glossary-entry-anchor title))
                         (format nil "chap-26.html#gl_~A"
                                 (hyperspec-glossary-entry-anchor title)))))
    ht))

(defun hyperspec-glossary-entry-anchor (title)
  (with-output-to-string (out)
    (loop for char across title
          do (case char
               ((#\*) (write-string "st" out))
               ((#\+) (write-string "pl" out))
               ((#\/) (write-string "sl" out))
               ((#\() (write-string "OP" out))
               ((#\)) (write-string "CP" out))
               ((#\Space) (write-char #\_ out))
               (t (write-char (char-downcase char) out))))))

(defun hyperspec-glossary-entry-filename-part (title)
  (let ((char (aref title 0)))
    (if (alpha-char-p char)
        (char-downcase char)
        #\9)))

;;; (TITLE CLHS-PATH-AND-FRAGMENT METASPEC-PATH-AND-FRAGMENT)
(defparameter *hyperspec-glossary-entry-map*
  (make-hyperspec-glossary-entry-map))

(defun find-hyperspec-glossary-entry-id (string)
  (let ((string (squeeze-whitespace string)))
    (first (gethash string *hyperspec-glossary-entry-map*))))

(defun find-hyperspec-glossary-entry-url (name &optional hyperspec-root)
  (let ((entry (gethash (squeeze-whitespace name)
                        *hyperspec-glossary-entry-map*)))
    (when entry
      (hyperspec-link hyperspec-root (second entry) (third entry)))))


;;;; Low-level interface to HyperSpec issues and issue summaries

;;; (TITLE CLHS-FILENAME)
(defparameter *hyperspec-issue-summaries*
  '(("SUMMARY:&ENVIRONMENT-BINDING-ORDER:FIRST" "iss001")
    ("SUMMARY:ACCESS-ERROR-NAME" "iss002")
    ("SUMMARY:ADJUST-ARRAY-DISPLACEMENT" "iss003")
    ("SUMMARY:ADJUST-ARRAY-FILL-POINTER" "iss004")
    ("SUMMARY:ADJUST-ARRAY-NOT-ADJUSTABLE:IMPLICIT-COPY" "iss005")
    ("SUMMARY:ALLOCATE-INSTANCE:ADD" "iss006")
    ("SUMMARY:ALLOW-LOCAL-INLINE:INLINE-NOTINLINE" "iss007")
    ("SUMMARY:ALLOW-OTHER-KEYS-NIL:PERMIT" "iss008")
    ("SUMMARY:AREF-1D" "iss009")
    ("SUMMARY:ARGUMENT-MISMATCH-ERROR-AGAIN:CONSISTENT" "iss010")
    ("SUMMARY:ARGUMENT-MISMATCH-ERROR-MOON:FIX" "iss011")
    ("SUMMARY:ARGUMENT-MISMATCH-ERROR:MORE-CLARIFICATIONS" "iss012")
    ("SUMMARY:ARGUMENTS-UNDERSPECIFIED:SPECIFY" "iss013")
    ("SUMMARY:ARRAY-DIMENSION-LIMIT-IMPLICATIONS:ALL-FIXNUM" "iss014")
    ("SUMMARY:ARRAY-TYPE-ELEMENT-TYPE-SEMANTICS:UNIFY-UPGRADING" "iss015")
    ("SUMMARY:ASSERT-ERROR-TYPE:ERROR" "iss016")
    ("SUMMARY:ASSOC-RASSOC-IF-KEY" "iss017")
    ("SUMMARY:ASSOC-RASSOC-IF-KEY:YES" "iss018")
    ("SUMMARY:BOA-AUX-INITIALIZATION:ERROR-ON-READ" "iss019")
    ("SUMMARY:BREAK-ON-WARNINGS-OBSOLETE:REMOVE" "iss020")
    ("SUMMARY:BROADCAST-STREAM-RETURN-VALUES:CLARIFY-MINIMALLY" "iss021")
    ("SUMMARY:BUTLAST-NEGATIVE:SHOULD-SIGNAL" "iss022")
    ("SUMMARY:CHANGE-CLASS-INITARGS:PERMIT" "iss023")
    ("SUMMARY:CHAR-NAME-CASE:X3J13-MAR-91" "iss024")
    ("SUMMARY:CHARACTER-LOOSE-ENDS:FIX" "iss025")
    ("SUMMARY:CHARACTER-PROPOSAL:2" "iss026")
    ("SUMMARY:CHARACTER-PROPOSAL:2-1-1" "iss027")
    ("SUMMARY:CHARACTER-PROPOSAL:2-1-2" "iss028")
    ("SUMMARY:CHARACTER-PROPOSAL:2-2-1" "iss029")
    ("SUMMARY:CHARACTER-PROPOSAL:2-3-1" "iss030")
    ("SUMMARY:CHARACTER-PROPOSAL:2-3-2" "iss031")
    ("SUMMARY:CHARACTER-PROPOSAL:2-3-3" "iss032")
    ("SUMMARY:CHARACTER-PROPOSAL:2-3-4" "iss033")
    ("SUMMARY:CHARACTER-PROPOSAL:2-3-5" "iss034")
    ("SUMMARY:CHARACTER-PROPOSAL:2-3-6" "iss035")
    ("SUMMARY:CHARACTER-PROPOSAL:2-4-1" "iss036")
    ("SUMMARY:CHARACTER-PROPOSAL:2-4-2" "iss037")
    ("SUMMARY:CHARACTER-PROPOSAL:2-4-3" "iss038")
    ("SUMMARY:CHARACTER-PROPOSAL:2-5-2" "iss039")
    ("SUMMARY:CHARACTER-PROPOSAL:2-5-6" "iss040")
    ("SUMMARY:CHARACTER-PROPOSAL:2-5-7" "iss041")
    ("SUMMARY:CHARACTER-PROPOSAL:2-6-1" "iss042")
    ("SUMMARY:CHARACTER-PROPOSAL:2-6-2" "iss043")
    ("SUMMARY:CHARACTER-PROPOSAL:2-6-3" "iss044")
    ("SUMMARY:CHARACTER-PROPOSAL:2-6-5" "iss045")
    ("SUMMARY:CHARACTER-VS-CHAR:LESS-INCONSISTENT-SHORT" "iss046")
    ("SUMMARY:CLASS-OBJECT-SPECIALIZER:AFFIRM" "iss047")
    ("SUMMARY:CLOS-CONDITIONS-AGAIN:ALLOW-SUBSET" "iss048")
    ("SUMMARY:CLOS-CONDITIONS:INTEGRATE" "iss049")
    ("SUMMARY:CLOS-ERROR-CHECKING-ORDER:NO-APPLICABLE-METHOD-FIRST" "iss050")
    ("SUMMARY:CLOS-MACRO-COMPILATION:MINIMAL" "iss051")
    ("SUMMARY:CLOSE-CONSTRUCTED-STREAM:ARGUMENT-STREAM-ONLY" "iss052")
    ("SUMMARY:CLOSED-STREAM-OPERATIONS:ALLOW-INQUIRY" "iss053")
    ("SUMMARY:COERCING-SETF-NAME-TO-FUNCTION:ALL-FUNCTION-NAMES" "iss054")
    ("SUMMARY:COLON-NUMBER" "iss055")
    ("SUMMARY:COMMON-FEATURES:SPECIFY" "iss056")
    ("SUMMARY:COMMON-TYPE:REMOVE" "iss057")
    ("SUMMARY:COMPILE-ARGUMENT-PROBLEMS-AGAIN:FIX" "iss058")
    ("SUMMARY:COMPILE-FILE-HANDLING-OF-TOP-LEVEL-FORMS:CLARIFY" "iss059")
    ("SUMMARY:COMPILE-FILE-OUTPUT-FILE-DEFAULTS:INPUT-FILE" "iss060")
    ("SUMMARY:COMPILE-FILE-PACKAGE" "iss061")
    ("SUMMARY:COMPILE-FILE-PATHNAME-ARGUMENTS:MAKE-CONSISTENT" "iss062")
    ("SUMMARY:COMPILE-FILE-SYMBOL-HANDLING:NEW-REQUIRE-CONSISTENCY" "iss063")
    ("SUMMARY:COMPILED-FUNCTION-REQUIREMENTS:TIGHTEN" "iss064")
    ("SUMMARY:COMPILER-DIAGNOSTICS:USE-HANDLER" "iss065")
    ("SUMMARY:COMPILER-LET-CONFUSION:ELIMINATE" "iss066")
    ("SUMMARY:COMPILER-VERBOSITY:LIKE-LOAD" "iss067")
    ("SUMMARY:COMPILER-WARNING-STREAM" "iss068")
    ("SUMMARY:COMPLEX-ATAN-BRANCH-CUT:TWEAK" "iss069")
    ("SUMMARY:COMPLEX-ATANH-BOGUS-FORMULA:TWEAK-MORE" "iss070")
    ("SUMMARY:COMPLEX-RATIONAL-RESULT:EXTEND" "iss071")
    ("SUMMARY:COMPUTE-APPLICABLE-METHODS:GENERIC" "iss072")
    ("SUMMARY:CONCATENATE-SEQUENCE:SIGNAL-ERROR" "iss073")
    ("SUMMARY:CONDITION-ACCESSORS-SETFABLE:NO" "iss074")
    ("SUMMARY:CONDITION-RESTARTS:BUGGY" "iss075")
    ("SUMMARY:CONDITION-RESTARTS:PERMIT-ASSOCIATION" "iss076")
    ("SUMMARY:CONDITION-SLOTS:HIDDEN" "iss077")
    ("SUMMARY:CONS-TYPE-SPECIFIER:ADD" "iss078")
    ("SUMMARY:CONSTANT-CIRCULAR-COMPILATION:YES" "iss079")
    ("SUMMARY:CONSTANT-COLLAPSING:GENERALIZE" "iss080")
    ("SUMMARY:CONSTANT-COMPILABLE-TYPES:SPECIFY" "iss081")
    ("SUMMARY:CONSTANT-FUNCTION-COMPILATION:NO" "iss082")
    ("SUMMARY:CONSTANT-MODIFICATION:DISALLOW" "iss083")
    ("SUMMARY:CONSTANTP-DEFINITION:INTENTIONAL" "iss084")
    ("SUMMARY:CONSTANTP-ENVIRONMENT:ADD-ARG" "iss085")
    ("SUMMARY:CONTAGION-ON-NUMERICAL-COMPARISONS:TRANSITIVE" "iss086")
    ("SUMMARY:COPY-SYMBOL-COPY-PLIST:COPY-LIST" "iss087")
    ("SUMMARY:COPY-SYMBOL-PRINT-NAME:EQUAL" "iss088")
    ("SUMMARY:DATA-IO:ADD-SUPPORT" "iss089")
    ("SUMMARY:DATA-TYPES-HIERARCHY-UNDERSPECIFIED" "iss090")
    ("SUMMARY:DEBUGGER-HOOK-VS-BREAK:CLARIFY" "iss091")
    ("SUMMARY:DECLARATION-SCOPE:NO-HOISTING" "iss092")
    ("SUMMARY:DECLARE-ARRAY-TYPE-ELEMENT-REFERENCES:RESTRICTIVE" "iss093")
    ("SUMMARY:DECLARE-FUNCTION-AMBIGUITY:DELETE-FTYPE-ABBREVIATION" "iss094")
    ("SUMMARY:DECLARE-MACROS:FLUSH" "iss095")
    ("SUMMARY:DECLARE-TYPE-FREE:LEXICAL" "iss096")
    ("SUMMARY:DECLS-AND-DOC" "iss097")
    ("SUMMARY:DECODE-UNIVERSAL-TIME-DAYLIGHT:LIKE-ENCODE" "iss098")
    ("SUMMARY:DEFCONSTANT-SPECIAL:NO" "iss099")
    ("SUMMARY:DEFGENERIC-DECLARE:ALLOW-MULTIPLE" "iss100")
    ("SUMMARY:DEFINE-COMPILER-MACRO:X3J13-NOV89" "iss101")
    ("SUMMARY:DEFINE-CONDITION-SYNTAX:INCOMPATIBLY-MORE-LIKE-DEFCLASS+EMPHASIZE-READ-ONLY"
     "iss102")
    ("SUMMARY:DEFINE-METHOD-COMBINATION-BEHAVIOR:CLARIFY" "iss103")
    ("SUMMARY:DEFINING-MACROS-NON-TOP-LEVEL:ALLOW" "iss104")
    ("SUMMARY:DEFMACRO-BLOCK-SCOPE:EXCLUDES-BINDINGS" "iss105")
    ("SUMMARY:DEFMACRO-LAMBDA-LIST:TIGHTEN-DESCRIPTION" "iss106")
    ("SUMMARY:DEFMETHOD-DECLARATION-SCOPE:CORRESPONDS-TO-BINDINGS" "iss107")
    ("SUMMARY:DEFPACKAGE:ADDITION" "iss108")
    ("SUMMARY:DEFSTRUCT-CONSTRUCTOR-KEY-MIXTURE:ALLOW-KEY" "iss109")
    ("SUMMARY:DEFSTRUCT-CONSTRUCTOR-OPTIONS:EXPLICIT" "iss110")
    ("SUMMARY:DEFSTRUCT-CONSTRUCTOR-SLOT-VARIABLES:NOT-BOUND" "iss111")
    ("SUMMARY:DEFSTRUCT-COPIER-ARGUMENT-TYPE:RESTRICT" "iss112")
    ("SUMMARY:DEFSTRUCT-COPIER:ARGUMENT-TYPE" "iss113")
    ("SUMMARY:DEFSTRUCT-DEFAULT-VALUE-EVALUATION:IFF-NEEDED" "iss114")
    ("SUMMARY:DEFSTRUCT-INCLUDE-DEFTYPE:EXPLICITLY-UNDEFINED" "iss115")
    ("SUMMARY:DEFSTRUCT-PRINT-FUNCTION-AGAIN:X3J13-MAR-93" "iss116")
    ("SUMMARY:DEFSTRUCT-PRINT-FUNCTION-INHERITANCE:YES" "iss117")
    ("SUMMARY:DEFSTRUCT-REDEFINITION:ERROR" "iss118")
    ("SUMMARY:DEFSTRUCT-SLOTS-CONSTRAINTS-NAME:DUPLICATES-ERROR" "iss119")
    ("SUMMARY:DEFSTRUCT-SLOTS-CONSTRAINTS-NUMBER" "iss120")
    ("SUMMARY:DEFTYPE-DESTRUCTURING:YES" "iss121")
    ("SUMMARY:DEFTYPE-KEY:ALLOW" "iss122")
    ("SUMMARY:DEFVAR-DOCUMENTATION:UNEVALUATED" "iss123")
    ("SUMMARY:DEFVAR-INIT-TIME:NOT-DELAYED" "iss124")
    ("SUMMARY:DEFVAR-INITIALIZATION:CONSERVATIVE" "iss125")
    ("SUMMARY:DEPRECATION-POSITION:LIMITED" "iss126")
    ("SUMMARY:DESCRIBE-INTERACTIVE:NO" "iss127")
    ("SUMMARY:DESCRIBE-UNDERSPECIFIED:DESCRIBE-OBJECT" "iss128")
    ("SUMMARY:DESTRUCTIVE-OPERATIONS:SPECIFY" "iss129")
    ("SUMMARY:DESTRUCTURING-BIND:NEW-MACRO" "iss130")
    ("SUMMARY:DISASSEMBLE-SIDE-EFFECT:DO-NOT-INSTALL" "iss131")
    ("SUMMARY:DISPLACED-ARRAY-PREDICATE:ADD" "iss132")
    ("SUMMARY:DO-SYMBOLS-BLOCK-SCOPE:ENTIRE-FORM" "iss133")
    ("SUMMARY:DO-SYMBOLS-DUPLICATES" "iss134")
    ("SUMMARY:DOCUMENTATION-FUNCTION-BUGS:FIX" "iss135")
    ("SUMMARY:DOCUMENTATION-FUNCTION-TANGLED:REQUIRE-ARGUMENT" "iss136")
    ("SUMMARY:DOTIMES-IGNORE:X3J13-MAR91" "iss137")
    ("SUMMARY:DOTTED-LIST-ARGUMENTS:CLARIFY" "iss138")
    ("SUMMARY:DOTTED-MACRO-FORMS:ALLOW" "iss139")
    ("SUMMARY:DRIBBLE-TECHNIQUE" "iss140")
    ("SUMMARY:DYNAMIC-EXTENT-FUNCTION:EXTEND" "iss141")
    ("SUMMARY:DYNAMIC-EXTENT:NEW-DECLARATION" "iss142")
    ("SUMMARY:EQUAL-STRUCTURE:MAYBE-STATUS-QUO" "iss143")
    ("SUMMARY:ERROR-TERMINOLOGY-WARNING:MIGHT" "iss144")
    ("SUMMARY:EVAL-OTHER:SELF-EVALUATE" "iss145")
    ("SUMMARY:EVAL-TOP-LEVEL:LOAD-LIKE-COMPILE-FILE" "iss146")
    ("SUMMARY:EVAL-WHEN-NON-TOP-LEVEL:GENERALIZE-EVAL-NEW-KEYWORDS" "iss147")
    ("SUMMARY:EVAL-WHEN-OBSOLETE-KEYWORDS:X3J13-MAR-1993" "iss148")
    ("SUMMARY:EVALHOOK-STEP-CONFUSION:FIX" "iss149")
    ("SUMMARY:EVALHOOK-STEP-CONFUSION:X3J13-NOV-89" "iss150")
    ("SUMMARY:EXIT-EXTENT-AND-CONDITION-SYSTEM:LIKE-DYNAMIC-BINDINGS" "iss151")
    ("SUMMARY:EXIT-EXTENT:MINIMAL" "iss152")
    ("SUMMARY:EXPT-RATIO:P.211" "iss153")
    ("SUMMARY:EXTENSIONS-POSITION:DOCUMENTATION" "iss154")
    ("SUMMARY:EXTERNAL-FORMAT-FOR-EVERY-FILE-CONNECTION:MINIMUM" "iss155")
    ("SUMMARY:EXTRA-RETURN-VALUES:NO" "iss156")
    ("SUMMARY:FILE-OPEN-ERROR:SIGNAL-FILE-ERROR" "iss157")
    ("SUMMARY:FIXNUM-NON-PORTABLE:TIGHTEN-DEFINITION" "iss158")
    ("SUMMARY:FLET-DECLARATIONS" "iss159")
    ("SUMMARY:FLET-DECLARATIONS:ALLOW" "iss160")
    ("SUMMARY:FLET-IMPLICIT-BLOCK:YES" "iss161")
    ("SUMMARY:FLOAT-UNDERFLOW:ADD-VARIABLES" "iss162")
    ("SUMMARY:FLOATING-POINT-CONDITION-NAMES:X3J13-NOV-89" "iss163")
    ("SUMMARY:FORMAT-ATSIGN-COLON" "iss164")
    ("SUMMARY:FORMAT-COLON-UPARROW-SCOPE" "iss165")
    ("SUMMARY:FORMAT-COMMA-INTERVAL" "iss166")
    ("SUMMARY:FORMAT-E-EXPONENT-SIGN:FORCE-SIGN" "iss167")
    ("SUMMARY:FORMAT-OP-C" "iss168")
    ("SUMMARY:FORMAT-PRETTY-PRINT:YES" "iss169")
    ("SUMMARY:FORMAT-STRING-ARGUMENTS:SPECIFY" "iss170")
    ("SUMMARY:FUNCTION-CALL-EVALUATION-ORDER:MORE-UNSPECIFIED" "iss171")
    ("SUMMARY:FUNCTION-COMPOSITION:JAN89-X3J13" "iss172")
    ("SUMMARY:FUNCTION-DEFINITION:JAN89-X3J13" "iss173")
    ("SUMMARY:FUNCTION-NAME:LARGE" "iss174")
    ("SUMMARY:FUNCTION-TYPE" "iss175")
    ("SUMMARY:FUNCTION-TYPE-ARGUMENT-TYPE-SEMANTICS:RESTRICTIVE" "iss176")
    ("SUMMARY:FUNCTION-TYPE-KEY-NAME:SPECIFY-KEYWORD" "iss177")
    ("SUMMARY:FUNCTION-TYPE-REST-LIST-ELEMENT:USE-ACTUAL-ARGUMENT-TYPE"
     "iss178")
    ("SUMMARY:FUNCTION-TYPE:X3J13-MARCH-88" "iss179")
    ("SUMMARY:GENERALIZE-PRETTY-PRINTER:UNIFY" "iss180")
    ("SUMMARY:GENERIC-FLET-POORLY-DESIGNED:DELETE" "iss181")
    ("SUMMARY:GENSYM-NAME-STICKINESS:LIKE-TEFLON" "iss182")
    ("SUMMARY:GENTEMP-BAD-IDEA:DEPRECATE" "iss183")
    ("SUMMARY:GET-MACRO-CHARACTER-READTABLE:NIL-STANDARD" "iss184")
    ("SUMMARY:GET-SETF-METHOD-ENVIRONMENT:ADD-ARG" "iss185")
    ("SUMMARY:HASH-TABLE-ACCESS:X3J13-MAR-89" "iss186")
    ("SUMMARY:HASH-TABLE-KEY-MODIFICATION:SPECIFY" "iss187")
    ("SUMMARY:HASH-TABLE-PACKAGE-GENERATORS:ADD-WITH-WRAPPER" "iss188")
    ("SUMMARY:HASH-TABLE-REHASH-SIZE-INTEGER" "iss189")
    ("SUMMARY:HASH-TABLE-SIZE:INTENDED-ENTRIES" "iss190")
    ("SUMMARY:HASH-TABLE-TESTS:ADD-EQUALP" "iss191")
    ("SUMMARY:IEEE-ATAN-BRANCH-CUT:SPLIT" "iss192")
    ("SUMMARY:IGNORE-USE-TERMINOLOGY:VALUE-ONLY" "iss193")
    ("SUMMARY:IMPORT-SETF-SYMBOL-PACKAGE" "iss194")
    ("SUMMARY:IN-PACKAGE-FUNCTIONALITY:MAR89-X3J13" "iss195")
    ("SUMMARY:IN-SYNTAX:MINIMAL" "iss196")
    ("SUMMARY:INITIALIZATION-FUNCTION-KEYWORD-CHECKING" "iss197")
    ("SUMMARY:ISO-COMPATIBILITY:ADD-SUBSTRATE" "iss198")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:11" "iss199")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:14" "iss200")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:24" "iss201")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:25" "iss202")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:27" "iss203")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:3" "iss204")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:4" "iss205")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:5" "iss206")
    ("SUMMARY:JUN90-TRIVIAL-ISSUES:9" "iss207")
    ("SUMMARY:KEYWORD-ARGUMENT-NAME-PACKAGE:ANY" "iss208")
    ("SUMMARY:LAST-N" "iss209")
    ("SUMMARY:LCM-NO-ARGUMENTS:1" "iss210")
    ("SUMMARY:LEXICAL-CONSTRUCT-GLOBAL-DEFINITION:UNDEFINED" "iss211")
    ("SUMMARY:LISP-PACKAGE-NAME:COMMON-LISP" "iss212")
    ("SUMMARY:LISP-SYMBOL-REDEFINITION-AGAIN:MORE-FIXES" "iss213")
    ("SUMMARY:LISP-SYMBOL-REDEFINITION:MAR89-X3J13" "iss214")
    ("SUMMARY:LOAD-OBJECTS:MAKE-LOAD-FORM" "iss215")
    ("SUMMARY:LOAD-TIME-EVAL:R**2-NEW-SPECIAL-FORM" "iss216")
    ("SUMMARY:LOAD-TIME-EVAL:R**3-NEW-SPECIAL-FORM" "iss217")
    ("SUMMARY:LOAD-TRUENAME:NEW-PATHNAME-VARIABLES" "iss218")
    ("SUMMARY:LOCALLY-TOP-LEVEL:SPECIAL-FORM" "iss219")
    ("SUMMARY:LOOP-AND-DISCREPANCY:NO-REITERATION" "iss220")
    ("SUMMARY:LOOP-FOR-AS-ON-TYPO:FIX-TYPO" "iss221")
    ("SUMMARY:LOOP-INITFORM-ENVIRONMENT:PARTIAL-INTERLEAVING-VAGUE" "iss222")
    ("SUMMARY:LOOP-MISCELLANEOUS-REPAIRS:FIX" "iss223")
    ("SUMMARY:LOOP-NAMED-BLOCK-NIL:OVERRIDE" "iss224")
    ("SUMMARY:LOOP-PRESENT-SYMBOLS-TYPO:FLUSH-WRONG-WORDS" "iss225")
    ("SUMMARY:LOOP-SYNTAX-OVERHAUL:REPAIR" "iss226")
    ("SUMMARY:MACRO-AS-FUNCTION:DISALLOW" "iss227")
    ("SUMMARY:MACRO-DECLARATIONS:MAKE-EXPLICIT" "iss228")
    ("SUMMARY:MACRO-ENVIRONMENT-EXTENT:DYNAMIC" "iss229")
    ("SUMMARY:MACRO-FUNCTION-ENVIRONMENT" "iss230")
    ("SUMMARY:MACRO-FUNCTION-ENVIRONMENT:YES" "iss231")
    ("SUMMARY:MACRO-SUBFORMS-TOP-LEVEL-P:ADD-CONSTRAINTS" "iss232")
    ("SUMMARY:MACROEXPAND-HOOK-DEFAULT:EXPLICITLY-VAGUE" "iss233")
    ("SUMMARY:MACROEXPAND-HOOK-INITIAL-VALUE:IMPLEMENTATION-DEPENDENT" "iss234")
    ("SUMMARY:MACROEXPAND-RETURN-VALUE:TRUE" "iss235")
    ("SUMMARY:MAKE-LOAD-FORM-CONFUSION:REWRITE" "iss236")
    ("SUMMARY:MAKE-LOAD-FORM-SAVING-SLOTS:NO-INITFORMS" "iss237")
    ("SUMMARY:MAKE-PACKAGE-USE-DEFAULT:IMPLEMENTATION-DEPENDENT" "iss238")
    ("SUMMARY:MAP-INTO:ADD-FUNCTION" "iss239")
    ("SUMMARY:MAPPING-DESTRUCTIVE-INTERACTION:EXPLICITLY-VAGUE" "iss240")
    ("SUMMARY:METACLASS-OF-SYSTEM-CLASS:UNSPECIFIED" "iss241")
    ("SUMMARY:METHOD-COMBINATION-ARGUMENTS:CLARIFY" "iss242")
    ("SUMMARY:METHOD-INITFORM:FORBID-CALL-NEXT-METHOD" "iss243")
    ("SUMMARY:MUFFLE-WARNING-CONDITION-ARGUMENT" "iss244")
    ("SUMMARY:MULTIPLE-VALUE-SETQ-ORDER:LIKE-SETF-OF-VALUES" "iss245")
    ("SUMMARY:MULTIPLE-VALUES-LIMIT-ON-VARIABLES:UNDEFINED" "iss246")
    ("SUMMARY:NINTERSECTION-DESTRUCTION" "iss247")
    ("SUMMARY:NINTERSECTION-DESTRUCTION:REVERT" "iss248")
    ("SUMMARY:NOT-AND-NULL-RETURN-VALUE:X3J13-MAR-93" "iss249")
    ("SUMMARY:NTH-VALUE:ADD" "iss250")
    ("SUMMARY:OPTIMIZE-DEBUG-INFO:NEW-QUALITY" "iss251")
    ("SUMMARY:PACKAGE-CLUTTER:REDUCE" "iss252")
    ("SUMMARY:PACKAGE-DELETION:NEW-FUNCTION" "iss253")
    ("SUMMARY:PACKAGE-FUNCTION-CONSISTENCY:MORE-PERMISSIVE" "iss254")
    ("SUMMARY:PARSE-ERROR-STREAM:SPLIT-TYPES" "iss255")
    ("SUMMARY:PATHNAME-COMPONENT-CASE:KEYWORD-ARGUMENT" "iss256")
    ("SUMMARY:PATHNAME-COMPONENT-VALUE:SPECIFY" "iss257")
    ("SUMMARY:PATHNAME-HOST-PARSING:RECOGNIZE-LOGICAL-HOST-NAMES" "iss258")
    ("SUMMARY:PATHNAME-LOGICAL:ADD" "iss259")
    ("SUMMARY:PATHNAME-PRINT-READ:SHARPSIGN-P" "iss260")
    ("SUMMARY:PATHNAME-STREAM" "iss261")
    ("SUMMARY:PATHNAME-STREAM:FILES-OR-SYNONYM" "iss262")
    ("SUMMARY:PATHNAME-SUBDIRECTORY-LIST:NEW-REPRESENTATION" "iss263")
    ("SUMMARY:PATHNAME-SYMBOL" "iss264")
    ("SUMMARY:PATHNAME-SYNTAX-ERROR-TIME:EXPLICITLY-VAGUE" "iss265")
    ("SUMMARY:PATHNAME-UNSPECIFIC-COMPONENT:NEW-TOKEN" "iss266")
    ("SUMMARY:PATHNAME-WILD:NEW-FUNCTIONS" "iss267")
    ("SUMMARY:PEEK-CHAR-READ-CHAR-ECHO:FIRST-READ-CHAR" "iss268")
    ("SUMMARY:PLIST-DUPLICATES:ALLOW" "iss269")
    ("SUMMARY:PRETTY-PRINT-INTERFACE" "iss270")
    ("SUMMARY:PRINC-READABLY:X3J13-DEC-91" "iss271")
    ("SUMMARY:PRINT-CASE-BEHAVIOR:CLARIFY" "iss272")
    ("SUMMARY:PRINT-CASE-PRINT-ESCAPE-INTERACTION:VERTICAL-BAR-RULE-NO-UPCASE"
     "iss273")
    ("SUMMARY:PRINT-CIRCLE-SHARED:RESPECT-PRINT-CIRCLE" "iss274")
    ("SUMMARY:PRINT-CIRCLE-STRUCTURE:USER-FUNCTIONS-WORK" "iss275")
    ("SUMMARY:PRINT-READABLY-BEHAVIOR:CLARIFY" "iss276")
    ("SUMMARY:PRINTER-WHITESPACE:JUST-ONE-SPACE" "iss277")
    ("SUMMARY:PROCLAIM-ETC-IN-COMPILE-FILE:NEW-MACRO" "iss278")
    ("SUMMARY:PUSH-EVALUATION-ORDER:FIRST-ITEM" "iss279")
    ("SUMMARY:PUSH-EVALUATION-ORDER:ITEM-FIRST" "iss280")
    ("SUMMARY:PUSHNEW-STORE-REQUIRED:UNSPECIFIED" "iss281")
    ("SUMMARY:QUOTE-SEMANTICS:NO-COPYING" "iss282")
    ("SUMMARY:RANGE-OF-COUNT-KEYWORD:NIL-OR-INTEGER" "iss283")
    ("SUMMARY:RANGE-OF-START-AND-END-PARAMETERS:INTEGER-AND-INTEGER-NIL"
     "iss284")
    ("SUMMARY:READ-AND-WRITE-BYTES:NEW-FUNCTIONS" "iss285")
    ("SUMMARY:READ-CASE-SENSITIVITY:READTABLE-KEYWORDS" "iss286")
    ("SUMMARY:READ-MODIFY-WRITE-EVALUATION-ORDER:DELAYED-ACCESS-STORES"
     "iss287")
    ("SUMMARY:READ-SUPPRESS-CONFUSING:GENERALIZE" "iss288")
    ("SUMMARY:READER-ERROR:NEW-TYPE" "iss289")
    ("SUMMARY:REAL-NUMBER-TYPE:X3J13-MAR-89" "iss290")
    ("SUMMARY:RECURSIVE-DEFTYPE:EXPLICITLY-VAGUE" "iss291")
    ("SUMMARY:REDUCE-ARGUMENT-EXTRACTION" "iss292")
    ("SUMMARY:REMF-DESTRUCTION-UNSPECIFIED:X3J13-MAR-89" "iss293")
    ("SUMMARY:REQUIRE-PATHNAME-DEFAULTS-AGAIN:X3J13-DEC-91" "iss294")
    ("SUMMARY:REQUIRE-PATHNAME-DEFAULTS-YET-AGAIN:RESTORE-ARGUMENT" "iss295")
    ("SUMMARY:REQUIRE-PATHNAME-DEFAULTS:ELIMINATE" "iss296")
    ("SUMMARY:REST-LIST-ALLOCATION:MAY-SHARE" "iss297")
    ("SUMMARY:RESULT-LISTS-SHARED:SPECIFY" "iss298")
    ("SUMMARY:RETURN-VALUES-UNSPECIFIED:SPECIFY" "iss299")
    ("SUMMARY:ROOM-DEFAULT-ARGUMENT:NEW-VALUE" "iss300")
    ("SUMMARY:SELF-MODIFYING-CODE:FORBID" "iss301")
    ("SUMMARY:SEQUENCE-TYPE-LENGTH:MUST-MATCH" "iss302")
    ("SUMMARY:SETF-APPLY-EXPANSION:IGNORE-EXPANDER" "iss303")
    ("SUMMARY:SETF-FIND-CLASS:ALLOW-NIL" "iss304")
    ("SUMMARY:SETF-FUNCTIONS-AGAIN:MINIMAL-CHANGES" "iss305")
    ("SUMMARY:SETF-GET-DEFAULT:EVALUATED-BUT-IGNORED" "iss306")
    ("SUMMARY:SETF-MACRO-EXPANSION:LAST" "iss307")
    ("SUMMARY:SETF-METHOD-VS-SETF-METHOD:RENAME-OLD-TERMS" "iss308")
    ("SUMMARY:SETF-MULTIPLE-STORE-VARIABLES:ALLOW" "iss309")
    ("SUMMARY:SETF-OF-APPLY:ONLY-AREF-AND-FRIENDS" "iss310")
    ("SUMMARY:SETF-OF-VALUES:ADD" "iss311")
    ("SUMMARY:SETF-SUB-METHODS:DELAYED-ACCESS-STORES" "iss312")
    ("SUMMARY:SHADOW-ALREADY-PRESENT" "iss313")
    ("SUMMARY:SHADOW-ALREADY-PRESENT:WORKS" "iss314")
    ("SUMMARY:SHARP-COMMA-CONFUSION:REMOVE" "iss315")
    ("SUMMARY:SHARP-O-FOOBAR:CONSEQUENCES-UNDEFINED" "iss316")
    ("SUMMARY:SHARP-STAR-DELIMITER:NORMAL-DELIMITER" "iss317")
    ("SUMMARY:SHARPSIGN-PLUS-MINUS-PACKAGE:KEYWORD" "iss318")
    ("SUMMARY:SLOT-MISSING-VALUES:SPECIFY" "iss319")
    ("SUMMARY:SLOT-VALUE-METACLASSES:LESS-MINIMAL" "iss320")
    ("SUMMARY:SPECIAL-FORM-P-MISNOMER:RENAME" "iss321")
    ("SUMMARY:SPECIAL-TYPE-SHADOWING:CLARIFY" "iss322")
    ("SUMMARY:STANDARD-INPUT-INITIAL-BINDING:DEFINED-CONTRACTS" "iss323")
    ("SUMMARY:STANDARD-REPERTOIRE-GRATUITOUS:RENAME" "iss324")
    ("SUMMARY:STEP-ENVIRONMENT:CURRENT" "iss325")
    ("SUMMARY:STEP-MINIMAL:PERMIT-PROGN" "iss326")
    ("SUMMARY:STREAM-ACCESS:ADD-TYPES-ACCESSORS" "iss327")
    ("SUMMARY:STREAM-CAPABILITIES:INTERACTIVE-STREAM-P" "iss328")
    ("SUMMARY:STRING-COERCION:MAKE-CONSISTENT" "iss329")
    ("SUMMARY:STRING-OUTPUT-STREAM-BASHING:UNDEFINED" "iss330")
    ("SUMMARY:STRUCTURE-READ-PRINT-SYNTAX:KEYWORDS" "iss331")
    ("SUMMARY:SUBSEQ-OUT-OF-BOUNDS" "iss332")
    ("SUMMARY:SUBSETTING-POSITION:NONE" "iss333")
    ("SUMMARY:SUBTYPEP-ENVIRONMENT:ADD-ARG" "iss334")
    ("SUMMARY:SUBTYPEP-TOO-VAGUE:CLARIFY-MORE" "iss335")
    ("SUMMARY:SXHASH-DEFINITION:SIMILAR-FOR-SXHASH" "iss336")
    ("SUMMARY:SYMBOL-MACROLET-DECLARE:ALLOW" "iss337")
    ("SUMMARY:SYMBOL-MACROLET-SEMANTICS:SPECIAL-FORM" "iss338")
    ("SUMMARY:SYMBOL-MACROLET-TYPE-DECLARATION:NO" "iss339")
    ("SUMMARY:SYMBOL-MACROS-AND-PROCLAIMED-SPECIALS:SIGNALS-AN-ERROR" "iss340")
    ("SUMMARY:SYMBOL-PRINT-ESCAPE-BEHAVIOR:CLARIFY" "iss341")
    ("SUMMARY:SYNTACTIC-ENVIRONMENT-ACCESS:RETRACTED-MAR91" "iss342")
    ("SUMMARY:TAGBODY-TAG-EXPANSION:NO" "iss343")
    ("SUMMARY:TAILP-NIL:T" "iss344")
    ("SUMMARY:TEST-NOT-IF-NOT:FLUSH-ALL" "iss345")
    ("SUMMARY:THE-AMBIGUITY:FOR-DECLARATION" "iss346")
    ("SUMMARY:THE-VALUES:RETURN-NUMBER-RECEIVED" "iss347")
    ("SUMMARY:TIME-ZONE-NON-INTEGER:ALLOW" "iss348")
    ("SUMMARY:TYPE-DECLARATION-ABBREVIATION:ALLOW-ALL" "iss349")
    ("SUMMARY:TYPE-OF-AND-PREDEFINED-CLASSES:TYPE-OF-HANDLES-FLOATS" "iss350")
    ("SUMMARY:TYPE-OF-AND-PREDEFINED-CLASSES:UNIFY-AND-EXTEND" "iss351")
    ("SUMMARY:TYPE-OF-UNDERCONSTRAINED:ADD-CONSTRAINTS" "iss352")
    ("SUMMARY:TYPE-SPECIFIER-ABBREVIATION:X3J13-JUN90-GUESS" "iss353")
    ("SUMMARY:UNDEFINED-VARIABLES-AND-FUNCTIONS:COMPROMISE" "iss354")
    ("SUMMARY:UNINITIALIZED-ELEMENTS:CONSEQUENCES-UNDEFINED" "iss355")
    ("SUMMARY:UNREAD-CHAR-AFTER-PEEK-CHAR:DONT-ALLOW" "iss356")
    ("SUMMARY:UNSOLICITED-MESSAGES:NOT-TO-SYSTEM-USER-STREAMS" "iss357")
    ("SUMMARY:VARIABLE-LIST-ASYMMETRY:SYMMETRIZE" "iss358")
    ("SUMMARY:WITH-ADDED-METHODS:DELETE" "iss359")
    ("SUMMARY:WITH-COMPILATION-UNIT:NEW-MACRO" "iss360")
    ("SUMMARY:WITH-OPEN-FILE-DOES-NOT-EXIST:STREAM-IS-NIL" "iss361")
    ("SUMMARY:WITH-OPEN-FILE-SETQ:EXPLICITLY-VAGUE" "iss362")
    ("SUMMARY:WITH-OPEN-FILE-STREAM-EXTENT:DYNAMIC-EXTENT" "iss363")
    ("SUMMARY:WITH-OUTPUT-TO-STRING-APPEND-STYLE:VECTOR-PUSH-EXTEND" "iss364")
    ("SUMMARY:WITH-STANDARD-IO-SYNTAX-READTABLE:X3J13-MAR-91" "iss365")))

;;; (TITLE CLHS-FILENAME)
(defparameter *hyperspec-issues*
  '(("ISSUE:&ENVIRONMENT-BINDING-ORDER" "iss001_w")
    ("ISSUE:ACCESS-ERROR-NAME" "iss002_w")
    ("ISSUE:ADJUST-ARRAY-DISPLACEMENT" "iss003_w")
    ("ISSUE:ADJUST-ARRAY-FILL-POINTER" "iss004_w")
    ("ISSUE:ADJUST-ARRAY-NOT-ADJUSTABLE" "iss005_w")
    ("ISSUE:ALLOCATE-INSTANCE" "iss006_w")
    ("ISSUE:ALLOW-LOCAL-INLINE" "iss007_w")
    ("ISSUE:ALLOW-OTHER-KEYS-NIL" "iss008_w")
    ("ISSUE:AREF-1D" "iss009_w")
    ("ISSUE:ARGUMENT-MISMATCH-ERROR-AGAIN" "iss010_w")
    ("ISSUE:ARGUMENT-MISMATCH-ERROR-MOON" "iss011_w")
    ("ISSUE:ARGUMENT-MISMATCH-ERROR" "iss012_w")
    ("ISSUE:ARGUMENTS-UNDERSPECIFIED" "iss013_w")
    ("ISSUE:ARRAY-DIMENSION-LIMIT-IMPLICATIONS" "iss014_w")
    ("ISSUE:ARRAY-TYPE-ELEMENT-TYPE-SEMANTICS" "iss015_w")
    ("ISSUE:ASSERT-ERROR-TYPE" "iss016_w")
    ("ISSUE:ASSOC-RASSOC-IF-KEY" "iss017_w")
    ("ISSUE:BOA-AUX-INITIALIZATION" "iss019_w")
    ("ISSUE:BREAK-ON-WARNINGS-OBSOLETE" "iss020_w")
    ("ISSUE:BROADCAST-STREAM-RETURN-VALUES" "iss021_w")
    ("ISSUE:BUTLAST-NEGATIVE" "iss022_w")
    ("ISSUE:CHANGE-CLASS-INITARGS" "iss023_w")
    ("ISSUE:CHAR-NAME-CASE" "iss024_w")
    ("ISSUE:CHARACTER-LOOSE-ENDS" "iss025_w")
    ("ISSUE:CHARACTER-PROPOSAL" "iss026_w")
    ("ISSUE:CHARACTER-VS-CHAR" "iss046_w")
    ("ISSUE:CLASS-OBJECT-SPECIALIZER" "iss047_w")
    ("ISSUE:CLOS-CONDITIONS-AGAIN" "iss048_w")
    ("ISSUE:CLOS-CONDITIONS" "iss049_w")
    ("ISSUE:CLOS-ERROR-CHECKING-ORDER" "iss050_w")
    ("ISSUE:CLOS-MACRO-COMPILATION" "iss051_w")
    ("ISSUE:CLOSE-CONSTRUCTED-STREAM" "iss052_w")
    ("ISSUE:CLOSED-STREAM-OPERATIONS" "iss053_w")
    ("ISSUE:COERCING-SETF-NAME-TO-FUNCTION" "iss054_w")
    ("ISSUE:COLON-NUMBER" "iss055_w")
    ("ISSUE:COMMON-FEATURES" "iss056_w")
    ("ISSUE:COMMON-TYPE" "iss057_w")
    ("ISSUE:COMPILE-ARGUMENT-PROBLEMS-AGAIN" "iss058_w")
    ("ISSUE:COMPILE-FILE-HANDLING-OF-TOP-LEVEL-FORMS" "iss059_w")
    ("ISSUE:COMPILE-FILE-OUTPUT-FILE-DEFAULTS" "iss060_w")
    ("ISSUE:COMPILE-FILE-PACKAGE" "iss061_w")
    ("ISSUE:COMPILE-FILE-PATHNAME-ARGUMENTS" "iss062_w")
    ("ISSUE:COMPILE-FILE-SYMBOL-HANDLING" "iss063_w")
    ("ISSUE:COMPILED-FUNCTION-REQUIREMENTS" "iss064_w")
    ("ISSUE:COMPILER-DIAGNOSTICS" "iss065_w")
    ("ISSUE:COMPILER-LET-CONFUSION" "iss066_w")
    ("ISSUE:COMPILER-VERBOSITY" "iss067_w")
    ("ISSUE:COMPILER-WARNING-STREAM" "iss068_w")
    ("ISSUE:COMPLEX-ATAN-BRANCH-CUT" "iss069_w")
    ("ISSUE:COMPLEX-ATANH-BOGUS-FORMULA" "iss070_w")
    ("ISSUE:COMPLEX-RATIONAL-RESULT" "iss071_w")
    ("ISSUE:COMPUTE-APPLICABLE-METHODS" "iss072_w")
    ("ISSUE:CONCATENATE-SEQUENCE" "iss073_w")
    ("ISSUE:CONDITION-ACCESSORS-SETFABLE" "iss074_w")
    ("ISSUE:CONDITION-RESTARTS" "iss075_w")
    ("ISSUE:CONDITION-SLOTS" "iss077_w")
    ("ISSUE:CONS-TYPE-SPECIFIER" "iss078_w")
    ("ISSUE:CONSTANT-CIRCULAR-COMPILATION" "iss079_w")
    ("ISSUE:CONSTANT-COLLAPSING" "iss080_w")
    ("ISSUE:CONSTANT-COMPILABLE-TYPES" "iss081_w")
    ("ISSUE:CONSTANT-FUNCTION-COMPILATION" "iss082_w")
    ("ISSUE:CONSTANT-MODIFICATION" "iss083_w")
    ("ISSUE:CONSTANTP-DEFINITION" "iss084_w")
    ("ISSUE:CONSTANTP-ENVIRONMENT" "iss085_w")
    ("ISSUE:CONTAGION-ON-NUMERICAL-COMPARISONS" "iss086_w")
    ("ISSUE:COPY-SYMBOL-COPY-PLIST" "iss087_w")
    ("ISSUE:COPY-SYMBOL-PRINT-NAME" "iss088_w")
    ("ISSUE:DATA-IO" "iss089_w")
    ("ISSUE:DATA-TYPES-HIERARCHY-UNDERSPECIFIED" "iss090_w")
    ("ISSUE:DEBUGGER-HOOK-VS-BREAK" "iss091_w")
    ("ISSUE:DECLARATION-SCOPE" "iss092_w")
    ("ISSUE:DECLARE-ARRAY-TYPE-ELEMENT-REFERENCES" "iss093_w")
    ("ISSUE:DECLARE-FUNCTION-AMBIGUITY" "iss094_w")
    ("ISSUE:DECLARE-MACROS" "iss095_w")
    ("ISSUE:DECLARE-TYPE-FREE" "iss096_w")
    ("ISSUE:DECLS-AND-DOC" "iss097_w")
    ("ISSUE:DECODE-UNIVERSAL-TIME-DAYLIGHT" "iss098_w")
    ("ISSUE:DEFCONSTANT-SPECIAL" "iss099_w")
    ("ISSUE:DEFGENERIC-DECLARE" "iss100_w")
    ("ISSUE:DEFINE-COMPILER-MACRO" "iss101_w")
    ("ISSUE:DEFINE-CONDITION-SYNTAX" "iss102_w")
    ("ISSUE:DEFINE-METHOD-COMBINATION-BEHAVIOR" "iss103_w")
    ("ISSUE:DEFINING-MACROS-NON-TOP-LEVEL" "iss104_w")
    ("ISSUE:DEFMACRO-BLOCK-SCOPE" "iss105_w")
    ("ISSUE:DEFMACRO-LAMBDA-LIST" "iss106_w")
    ("ISSUE:DEFMETHOD-DECLARATION-SCOPE" "iss107_w")
    ("ISSUE:DEFPACKAGE" "iss108_w")
    ("ISSUE:DEFSTRUCT-CONSTRUCTOR-KEY-MIXTURE" "iss109_w")
    ("ISSUE:DEFSTRUCT-CONSTRUCTOR-OPTIONS" "iss110_w")
    ("ISSUE:DEFSTRUCT-CONSTRUCTOR-SLOT-VARIABLES" "iss111_w")
    ("ISSUE:DEFSTRUCT-COPIER-ARGUMENT-TYPE" "iss112_w")
    ("ISSUE:DEFSTRUCT-COPIER" "iss113_w")
    ("ISSUE:DEFSTRUCT-DEFAULT-VALUE-EVALUATION" "iss114_w")
    ("ISSUE:DEFSTRUCT-INCLUDE-DEFTYPE" "iss115_w")
    ("ISSUE:DEFSTRUCT-PRINT-FUNCTION-AGAIN" "iss116_w")
    ("ISSUE:DEFSTRUCT-PRINT-FUNCTION-INHERITANCE" "iss117_w")
    ("ISSUE:DEFSTRUCT-REDEFINITION" "iss118_w")
    ("ISSUE:DEFSTRUCT-SLOTS-CONSTRAINTS-NAME" "iss119_w")
    ("ISSUE:DEFSTRUCT-SLOTS-CONSTRAINTS-NUMBER" "iss120_w")
    ("ISSUE:DEFTYPE-DESTRUCTURING" "iss121_w")
    ("ISSUE:DEFTYPE-KEY" "iss122_w")
    ("ISSUE:DEFVAR-DOCUMENTATION" "iss123_w")
    ("ISSUE:DEFVAR-INIT-TIME" "iss124_w")
    ("ISSUE:DEFVAR-INITIALIZATION" "iss125_w")
    ("ISSUE:DEPRECATION-POSITION" "iss126_w")
    ("ISSUE:DESCRIBE-INTERACTIVE" "iss127_w")
    ("ISSUE:DESCRIBE-UNDERSPECIFIED" "iss128_w")
    ("ISSUE:DESTRUCTIVE-OPERATIONS" "iss129_w")
    ("ISSUE:DESTRUCTURING-BIND" "iss130_w")
    ("ISSUE:DISASSEMBLE-SIDE-EFFECT" "iss131_w")
    ("ISSUE:DISPLACED-ARRAY-PREDICATE" "iss132_w")
    ("ISSUE:DO-SYMBOLS-BLOCK-SCOPE" "iss133_w")
    ("ISSUE:DO-SYMBOLS-DUPLICATES" "iss134_w")
    ("ISSUE:DOCUMENTATION-FUNCTION-BUGS" "iss135_w")
    ("ISSUE:DOCUMENTATION-FUNCTION-TANGLED" "iss136_w")
    ("ISSUE:DOTIMES-IGNORE" "iss137_w")
    ("ISSUE:DOTTED-LIST-ARGUMENTS" "iss138_w")
    ("ISSUE:DOTTED-MACRO-FORMS" "iss139_w")
    ("ISSUE:DRIBBLE-TECHNIQUE" "iss140_w")
    ("ISSUE:DYNAMIC-EXTENT-FUNCTION" "iss141_w")
    ("ISSUE:DYNAMIC-EXTENT" "iss142_w")
    ("ISSUE:EQUAL-STRUCTURE" "iss143_w")
    ("ISSUE:ERROR-TERMINOLOGY-WARNING" "iss144_w")
    ("ISSUE:EVAL-OTHER" "iss145_w")
    ("ISSUE:EVAL-TOP-LEVEL" "iss146_w")
    ("ISSUE:EVAL-WHEN-NON-TOP-LEVEL" "iss147_w")
    ("ISSUE:EVAL-WHEN-OBSOLETE-KEYWORDS" "iss148_w")
    ("ISSUE:EVALHOOK-STEP-CONFUSION" "iss149_w")
    ("ISSUE:EXIT-EXTENT-AND-CONDITION-SYSTEM" "iss151_w")
    ("ISSUE:EXIT-EXTENT" "iss152_w")
    ("ISSUE:EXPT-RATIO" "iss153_w")
    ("ISSUE:EXTENSIONS-POSITION" "iss154_w")
    ("ISSUE:EXTERNAL-FORMAT-FOR-EVERY-FILE-CONNECTION" "iss155_w")
    ("ISSUE:EXTRA-RETURN-VALUES" "iss156_w")
    ("ISSUE:FILE-OPEN-ERROR" "iss157_w")
    ("ISSUE:FIXNUM-NON-PORTABLE" "iss158_w")
    ("ISSUE:FLET-DECLARATIONS" "iss159_w")
    ("ISSUE:FLET-IMPLICIT-BLOCK" "iss161_w")
    ("ISSUE:FLOAT-UNDERFLOW" "iss162_w")
    ("ISSUE:FLOATING-POINT-CONDITION-NAMES" "iss163_w")
    ("ISSUE:FORMAT-ATSIGN-COLON" "iss164_w")
    ("ISSUE:FORMAT-COLON-UPARROW-SCOPE" "iss165_w")
    ("ISSUE:FORMAT-COMMA-INTERVAL" "iss166_w")
    ("ISSUE:FORMAT-E-EXPONENT-SIGN" "iss167_w")
    ("ISSUE:FORMAT-OP-C" "iss168_w")
    ("ISSUE:FORMAT-PRETTY-PRINT" "iss169_w")
    ("ISSUE:FORMAT-STRING-ARGUMENTS" "iss170_w")
    ("ISSUE:FUNCTION-CALL-EVALUATION-ORDER" "iss171_w")
    ("ISSUE:FUNCTION-COMPOSITION" "iss172_w")
    ("ISSUE:FUNCTION-DEFINITION" "iss173_w")
    ("ISSUE:FUNCTION-NAME" "iss174_w")
    ("ISSUE:FUNCTION-TYPE-ARGUMENT-TYPE-SEMANTICS" "iss176_w")
    ("ISSUE:FUNCTION-TYPE-KEY-NAME" "iss177_w")
    ("ISSUE:FUNCTION-TYPE-REST-LIST-ELEMENT" "iss178_w")
    ("ISSUE:FUNCTION-TYPE" "iss175_w")
    ("ISSUE:GENERALIZE-PRETTY-PRINTER" "iss180_w")
    ("ISSUE:GENERIC-FLET-POORLY-DESIGNED" "iss181_w")
    ("ISSUE:GENSYM-NAME-STICKINESS" "iss182_w")
    ("ISSUE:GENTEMP-BAD-IDEA" "iss183_w")
    ("ISSUE:GET-MACRO-CHARACTER-READTABLE" "iss184_w")
    ("ISSUE:GET-SETF-METHOD-ENVIRONMENT" "iss185_w")
    ("ISSUE:HASH-TABLE-ACCESS" "iss186_w")
    ("ISSUE:HASH-TABLE-KEY-MODIFICATION" "iss187_w")
    ("ISSUE:HASH-TABLE-PACKAGE-GENERATORS" "iss188_w")
    ("ISSUE:HASH-TABLE-REHASH-SIZE-INTEGER" "iss189_w")
    ("ISSUE:HASH-TABLE-SIZE" "iss190_w")
    ("ISSUE:HASH-TABLE-TESTS" "iss191_w")
    ("ISSUE:IEEE-ATAN-BRANCH-CUT" "iss192_w")
    ("ISSUE:IGNORE-USE-TERMINOLOGY" "iss193_w")
    ("ISSUE:IMPORT-SETF-SYMBOL-PACKAGE" "iss194_w")
    ("ISSUE:IN-PACKAGE-FUNCTIONALITY" "iss195_w")
    ("ISSUE:IN-SYNTAX" "iss196_w")
    ("ISSUE:INITIALIZATION-FUNCTION-KEYWORD-CHECKING" "iss197_w")
    ("ISSUE:ISO-COMPATIBILITY" "iss198_w")
    ("ISSUE:JUN90-TRIVIAL-ISSUES" "iss199_w")
    ("ISSUE:KEYWORD-ARGUMENT-NAME-PACKAGE" "iss208_w")
    ("ISSUE:LAST-N" "iss209_w")
    ("ISSUE:LCM-NO-ARGUMENTS" "iss210_w")
    ("ISSUE:LEXICAL-CONSTRUCT-GLOBAL-DEFINITION" "iss211_w")
    ("ISSUE:LISP-PACKAGE-NAME" "iss212_w")
    ("ISSUE:LISP-SYMBOL-REDEFINITION-AGAIN" "iss213_w")
    ("ISSUE:LISP-SYMBOL-REDEFINITION" "iss214_w")
    ("ISSUE:LOAD-OBJECTS" "iss215_w")
    ("ISSUE:LOAD-TIME-EVAL" "iss216_w")
    ("ISSUE:LOAD-TRUENAME" "iss218_w")
    ("ISSUE:LOCALLY-TOP-LEVEL" "iss219_w")
    ("ISSUE:LOOP-AND-DISCREPANCY" "iss220_w")
    ("ISSUE:LOOP-FOR-AS-ON-TYPO" "iss221_w")
    ("ISSUE:LOOP-INITFORM-ENVIRONMENT" "iss222_w")
    ("ISSUE:LOOP-MISCELLANEOUS-REPAIRS" "iss223_w")
    ("ISSUE:LOOP-NAMED-BLOCK-NIL" "iss224_w")
    ("ISSUE:LOOP-PRESENT-SYMBOLS-TYPO" "iss225_w")
    ("ISSUE:LOOP-SYNTAX-OVERHAUL" "iss226_w")
    ("ISSUE:MACRO-AS-FUNCTION" "iss227_w")
    ("ISSUE:MACRO-DECLARATIONS" "iss228_w")
    ("ISSUE:MACRO-ENVIRONMENT-EXTENT" "iss229_w")
    ("ISSUE:MACRO-FUNCTION-ENVIRONMENT" "iss230_w")
    ("ISSUE:MACRO-SUBFORMS-TOP-LEVEL-P" "iss232_w")
    ("ISSUE:MACROEXPAND-HOOK-DEFAULT" "iss233_w")
    ("ISSUE:MACROEXPAND-HOOK-INITIAL-VALUE" "iss234_w")
    ("ISSUE:MACROEXPAND-RETURN-VALUE" "iss235_w")
    ("ISSUE:MAKE-LOAD-FORM-CONFUSION" "iss236_w")
    ("ISSUE:MAKE-LOAD-FORM-SAVING-SLOTS" "iss237_w")
    ("ISSUE:MAKE-PACKAGE-USE-DEFAULT" "iss238_w")
    ("ISSUE:MAP-INTO" "iss239_w")
    ("ISSUE:MAPPING-DESTRUCTIVE-INTERACTION" "iss240_w")
    ("ISSUE:METACLASS-OF-SYSTEM-CLASS" "iss241_w")
    ("ISSUE:METHOD-COMBINATION-ARGUMENTS" "iss242_w")
    ("ISSUE:METHOD-INITFORM" "iss243_w")
    ("ISSUE:MUFFLE-WARNING-CONDITION-ARGUMENT" "iss244_w")
    ("ISSUE:MULTIPLE-VALUE-SETQ-ORDER" "iss245_w")
    ("ISSUE:MULTIPLE-VALUES-LIMIT-ON-VARIABLES" "iss246_w")
    ("ISSUE:NINTERSECTION-DESTRUCTION" "iss247_w")
    ("ISSUE:NOT-AND-NULL-RETURN-VALUE" "iss249_w")
    ("ISSUE:NTH-VALUE" "iss250_w")
    ("ISSUE:OPTIMIZE-DEBUG-INFO" "iss251_w")
    ("ISSUE:PACKAGE-CLUTTER" "iss252_w")
    ("ISSUE:PACKAGE-DELETION" "iss253_w")
    ("ISSUE:PACKAGE-FUNCTION-CONSISTENCY" "iss254_w")
    ("ISSUE:PARSE-ERROR-STREAM" "iss255_w")
    ("ISSUE:PATHNAME-COMPONENT-CASE" "iss256_w")
    ("ISSUE:PATHNAME-COMPONENT-VALUE" "iss257_w")
    ("ISSUE:PATHNAME-HOST-PARSING" "iss258_w")
    ("ISSUE:PATHNAME-LOGICAL" "iss259_w")
    ("ISSUE:PATHNAME-PRINT-READ" "iss260_w")
    ("ISSUE:PATHNAME-STREAM" "iss261_w")
    ("ISSUE:PATHNAME-SUBDIRECTORY-LIST" "iss263_w")
    ("ISSUE:PATHNAME-SYMBOL" "iss264_w")
    ("ISSUE:PATHNAME-SYNTAX-ERROR-TIME" "iss265_w")
    ("ISSUE:PATHNAME-UNSPECIFIC-COMPONENT" "iss266_w")
    ("ISSUE:PATHNAME-WILD" "iss267_w")
    ("ISSUE:PEEK-CHAR-READ-CHAR-ECHO" "iss268_w")
    ("ISSUE:PLIST-DUPLICATES" "iss269_w")
    ("ISSUE:PRETTY-PRINT-INTERFACE" "iss270_w")
    ("ISSUE:PRINC-READABLY" "iss271_w")
    ("ISSUE:PRINT-CASE-BEHAVIOR" "iss272_w")
    ("ISSUE:PRINT-CASE-PRINT-ESCAPE-INTERACTION" "iss273_w")
    ("ISSUE:PRINT-CIRCLE-SHARED" "iss274_w")
    ("ISSUE:PRINT-CIRCLE-STRUCTURE" "iss275_w")
    ("ISSUE:PRINT-READABLY-BEHAVIOR" "iss276_w")
    ("ISSUE:PRINTER-WHITESPACE" "iss277_w")
    ("ISSUE:PROCLAIM-ETC-IN-COMPILE-FILE" "iss278_w")
    ("ISSUE:PUSH-EVALUATION-ORDER" "iss279_w")
    ("ISSUE:PUSHNEW-STORE-REQUIRED" "iss281_w")
    ("ISSUE:QUOTE-SEMANTICS" "iss282_w")
    ("ISSUE:RANGE-OF-COUNT-KEYWORD" "iss283_w")
    ("ISSUE:RANGE-OF-START-AND-END-PARAMETERS" "iss284_w")
    ("ISSUE:READ-AND-WRITE-BYTES" "iss285_w")
    ("ISSUE:READ-CASE-SENSITIVITY" "iss286_w")
    ("ISSUE:READ-MODIFY-WRITE-EVALUATION-ORDER" "iss287_w")
    ("ISSUE:READ-SUPPRESS-CONFUSING" "iss288_w")
    ("ISSUE:READER-ERROR" "iss289_w")
    ("ISSUE:REAL-NUMBER-TYPE" "iss290_w")
    ("ISSUE:RECURSIVE-DEFTYPE" "iss291_w")
    ("ISSUE:REDUCE-ARGUMENT-EXTRACTION" "iss292_w")
    ("ISSUE:REMF-DESTRUCTION-UNSPECIFIED" "iss293_w")
    ("ISSUE:REQUIRE-PATHNAME-DEFAULTS-AGAIN" "iss294_w")
    ("ISSUE:REQUIRE-PATHNAME-DEFAULTS-YET-AGAIN" "iss295_w")
    ("ISSUE:REQUIRE-PATHNAME-DEFAULTS" "iss296_w")
    ("ISSUE:REST-LIST-ALLOCATION" "iss297_w")
    ("ISSUE:RESULT-LISTS-SHARED" "iss298_w")
    ("ISSUE:RETURN-VALUES-UNSPECIFIED" "iss299_w")
    ("ISSUE:ROOM-DEFAULT-ARGUMENT" "iss300_w")
    ("ISSUE:SELF-MODIFYING-CODE" "iss301_w")
    ("ISSUE:SEQUENCE-TYPE-LENGTH" "iss302_w")
    ("ISSUE:SETF-APPLY-EXPANSION" "iss303_w")
    ("ISSUE:SETF-FIND-CLASS" "iss304_w")
    ("ISSUE:SETF-FUNCTIONS-AGAIN" "iss305_w")
    ("ISSUE:SETF-GET-DEFAULT" "iss306_w")
    ("ISSUE:SETF-MACRO-EXPANSION" "iss307_w")
    ("ISSUE:SETF-METHOD-VS-SETF-METHOD" "iss308_w")
    ("ISSUE:SETF-MULTIPLE-STORE-VARIABLES" "iss309_w")
    ("ISSUE:SETF-OF-APPLY" "iss310_w")
    ("ISSUE:SETF-OF-VALUES" "iss311_w")
    ("ISSUE:SETF-SUB-METHODS" "iss312_w")
    ("ISSUE:SHADOW-ALREADY-PRESENT" "iss313_w")
    ("ISSUE:SHARP-COMMA-CONFUSION" "iss315_w")
    ("ISSUE:SHARP-O-FOOBAR" "iss316_w")
    ("ISSUE:SHARP-STAR-DELIMITER" "iss317_w")
    ("ISSUE:SHARPSIGN-PLUS-MINUS-PACKAGE" "iss318_w")
    ("ISSUE:SLOT-MISSING-VALUES" "iss319_w")
    ("ISSUE:SLOT-VALUE-METACLASSES" "iss320_w")
    ("ISSUE:SPECIAL-FORM-P-MISNOMER" "iss321_w")
    ("ISSUE:SPECIAL-TYPE-SHADOWING" "iss322_w")
    ("ISSUE:STANDARD-INPUT-INITIAL-BINDING" "iss323_w")
    ("ISSUE:STANDARD-REPERTOIRE-GRATUITOUS" "iss324_w")
    ("ISSUE:STEP-ENVIRONMENT" "iss325_w")
    ("ISSUE:STEP-MINIMAL" "iss326_w")
    ("ISSUE:STREAM-ACCESS" "iss327_w")
    ("ISSUE:STREAM-CAPABILITIES" "iss328_w")
    ("ISSUE:STRING-COERCION" "iss329_w")
    ("ISSUE:STRING-OUTPUT-STREAM-BASHING" "iss330_w")
    ("ISSUE:STRUCTURE-READ-PRINT-SYNTAX" "iss331_w")
    ("ISSUE:SUBSEQ-OUT-OF-BOUNDS" "iss332_w")
    ("ISSUE:SUBSETTING-POSITION" "iss333_w")
    ("ISSUE:SUBTYPEP-ENVIRONMENT" "iss334_w")
    ("ISSUE:SUBTYPEP-TOO-VAGUE" "iss335_w")
    ("ISSUE:SXHASH-DEFINITION" "iss336_w")
    ("ISSUE:SYMBOL-MACROLET-DECLARE" "iss337_w")
    ("ISSUE:SYMBOL-MACROLET-SEMANTICS" "iss338_w")
    ("ISSUE:SYMBOL-MACROLET-TYPE-DECLARATION" "iss339_w")
    ("ISSUE:SYMBOL-MACROS-AND-PROCLAIMED-SPECIALS" "iss340_w")
    ("ISSUE:SYMBOL-PRINT-ESCAPE-BEHAVIOR" "iss341_w")
    ("ISSUE:SYNTACTIC-ENVIRONMENT-ACCESS" "iss342_w")
    ("ISSUE:TAGBODY-TAG-EXPANSION" "iss343_w")
    ("ISSUE:TAILP-NIL" "iss344_w")
    ("ISSUE:TEST-NOT-IF-NOT" "iss345_w")
    ("ISSUE:THE-AMBIGUITY" "iss346_w")
    ("ISSUE:THE-VALUES" "iss347_w")
    ("ISSUE:TIME-ZONE-NON-INTEGER" "iss348_w")
    ("ISSUE:TYPE-DECLARATION-ABBREVIATION" "iss349_w")
    ("ISSUE:TYPE-OF-AND-PREDEFINED-CLASSES" "iss350_w")
    ("ISSUE:TYPE-OF-UNDERCONSTRAINED" "iss352_w")
    ("ISSUE:TYPE-SPECIFIER-ABBREVIATION" "iss353_w")
    ("ISSUE:UNDEFINED-VARIABLES-AND-FUNCTIONS" "iss354_w")
    ("ISSUE:UNINITIALIZED-ELEMENTS" "iss355_w")
    ("ISSUE:UNREAD-CHAR-AFTER-PEEK-CHAR" "iss356_w")
    ("ISSUE:UNSOLICITED-MESSAGES" "iss357_w")
    ("ISSUE:VARIABLE-LIST-ASYMMETRY" "iss358_w")
    ("ISSUE:WITH-ADDED-METHODS" "iss359_w")
    ("ISSUE:WITH-COMPILATION-UNIT" "iss360_w")
    ("ISSUE:WITH-OPEN-FILE-DOES-NOT-EXIST" "iss361_w")
    ("ISSUE:WITH-OPEN-FILE-SETQ" "iss362_w")
    ("ISSUE:WITH-OPEN-FILE-STREAM-EXTENT" "iss363_w")
    ("ISSUE:WITH-OUTPUT-TO-STRING-APPEND-STYLE" "iss364_w")
    ("ISSUE:WITH-STANDARD-IO-SYNTAX-READTABLE" "iss365_w")))

(defun make-hyperspec-issue-map ()
  (let ((ht (make-hash-table :test #'equalp)))
    (loop for entry in *hyperspec-issues*
          do (setf (gethash (first entry) ht) entry))
    (loop for entry in *hyperspec-issue-summaries*
          do (setf (gethash (first entry) ht) entry))
    ht))

(defparameter *hyperspec-issue-map* (make-hyperspec-issue-map))

(defun find-hyperspec-issue-id (name)
  (first (gethash name *hyperspec-issue-map*)))

(defun find-hyperspec-issue-url (name &optional hyperspec-root)
  (let ((filename (second (gethash name *hyperspec-issue-map*))))
    (when filename
      (hyperspec-link hyperspec-root
                      (format nil "Issues/~A.htm" filename)
                      (metaspec-issue-file-name name)))))

(defun metaspec-issue-file-name (name)
  (let ((name (cond ((starts-with-subseq "ISSUE:" name)
                     (subseq name 6))
                    ;; The Metaspec doesn't have summary pages, just
                    ;; go to the issue.
                    ((starts-with-subseq "SUMMARY:" name)
                     (subseq name 8 (position #\: name :start 8)))
                    (t
                     (assert nil)))))
    (with-output-to-string (out)
      (write-string "i_" out)
      (loop for char across name
            do (if (char= char #\&)
                   (write-string "amp" out)
                   (write-char (char-downcase char) out)))
      (write-string ".html" out))))


(defun make-hyperspec-root (kind url)
  (if kind
      `(,kind ,url)
      url))

(defun hyperspec-link (root clhs-name metaspec-name)
  (multiple-value-bind (kind root) (parse-hyperspec-root root)
    (format nil "~@[~A~]~A" root
            (ecase kind
              ((nil :hyperspec) clhs-name)
              ((:metaspec) metaspec-name)))))

(defun parse-hyperspec-root (root)
  (if (and root (listp root))
      (destructuring-bind (kind url) root
        (assert (member kind '(:hyperspec :metaspec)))
        (values kind url))
      (values nil root)))

(defun hyperspec-root-kind (root)
  (nth-value 0 (parse-hyperspec-root root)))

(defun hyperspec-root-root (root)
  (nth-value 1 (parse-hyperspec-root root)))
