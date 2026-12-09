module m_dflowfm_io
   use m_dflowfm_io_generated, only: MduModel
   use m_dflowfm_io_core, only: MduIssue, DFLOWFM_IO_RESULT_SUCCESS, DFLOWFM_IO_RESULT_ERROR, &
                               MDU_SEVERITY_DEBUG, MDU_SEVERITY_INFO, MDU_SEVERITY_WARNING, MDU_SEVERITY_ERROR
   implicit none(type, external)
   private

   public :: MduModel, MduIssue
   public :: DFLOWFM_IO_RESULT_SUCCESS, DFLOWFM_IO_RESULT_ERROR
   public :: MDU_SEVERITY_DEBUG, MDU_SEVERITY_INFO, MDU_SEVERITY_WARNING, MDU_SEVERITY_ERROR

end module m_dflowfm_io
