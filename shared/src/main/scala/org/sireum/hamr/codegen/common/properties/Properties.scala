// #Sireum

package org.sireum.hamr.codegen.common.properties

import org.sireum._
import org.sireum.hamr.ir.Property
import org.sireum.hamr.ir.ValueProp

object OsateProperties {
  val DATA_MODEL__DATA_REPRESENTATION: String = "Data_Model::Data_Representation"
  val DATA_MODEL__DIMENSION: String = "Data_Model::Dimension"
  val DATA_MODEL__BASE_TYPE: String = "Data_Model::Base_Type"
  val DATA_MODEL__ENUMERATORS: String = "Data_Model::Enumerators"

  val THREAD_PROPERTIES__DISPATCH_PROTOCOL: String = "Thread_Properties::Dispatch_Protocol"
  val THREAD_PROPERTIES__DISPATCH_TRIGGER: String = "Thread_Properties::Dispatch_Trigger"
  val THREAD_PROPERTIES__DEQUEUE_PROTOCOL: String = "Thread_Properties::Dequeue_Protocol"
  val THREAD_PROPERTIES__DEQUEUED_ITEMS: String = "Thread_Properties::Dequeued_Items"
  val THREAD_PROPERTIES__DISPATCH_ABLE: String = "Thread_Properties::Dispatch_Able"
  val THREAD_PROPERTIES__PRIORITY: String = "Thread_Properties::Priority"
  val THREAD_PROPERTIES__URGENCY: String = "Thread_Properties::Urgency"

  val DEPLOYMENT_PROPERTIES__ACTUAL_PROCESSOR_BINDING: String = "Deployment_Properties::Actual_Processor_Binding"
  val COMMUNICATION_PROPERTIES__INPUT_TIME: String = "Communication_Properties::Input_Time"
  val COMMUNICATION_PROPERTIES__OVERFLOW_HANDLING_PROTOCOL: String = "Communication_Properties::Overflow_Handling_Protocol"
  val COMMUNICATION_PROPERTIES__QUEUE_PROCESSING_PROTOCOL: String = "Communication_Properties::Queue_Processing_Protocol"
  val COMMUNICATION_PROPERTIES__QUEUE_SIZE: String = "Communication_Properties::Queue_Size"

  val MEMORY_PROPERTIES__DATA_SIZE: String = "Memory_Properties::Data_Size"
  val MEMORY_PROPERTIES__STACK_SIZE: String = "Memory_Properties::Stack_Size"

  val PROGRAMMING_PROPERTIES__INITIALIZE_ENTRYPOINT_SOURCE_TEXT: String = "Programming_Properties::Initialize_Entrypoint_Source_Text"
  val PROGRAMMING_PROPERTIES__SOURCE_TEXT: String = "Programming_Properties::Source_Text"
  val PROGRAMMING_PROPERTIES__COMPUTE_ENTRYPOINT_SOURCE_TEXT: String = "Programming_Properties::Compute_Entrypoint_Source_Text"

  val TIMING_PROPERTIES__COMPUTE_EXECUTION_TIME: String = "Timing_Properties::Compute_Execution_Time"
  val TIMING_PROPERTIES__DISPATCH_OFFSET: String = "Timing_Properties::Dispatch_Offset"
  val TIMING_PROPERTIES__CLOCK_PERIOD: String = "Timing_Properties::Clock_Period"
  val TIMING_PROPERTIES__FIRST_DISPATCH_TIME: String = "Timing_Properties::First_Dispatch_Time"
  val TIMING_PROPERTIES__FRAME_PERIOD: String = "Timing_Properties::Frame_Period"
  val TIMING_PROPERTIES__PERIOD: String = "Timing_Properties::Period"
  val TIMING_PROPERTIES__SLOT_TIME: String = "Timing_Properties::Slot_Time"
}

object HamrProperties {

  val HAMR__PLATFORM: String = "HAMR::Platform"
  val HAMR__HW: String = "HAMR::HW"

  val HAMR__ARRAY_SIZE_KIND: String = "HAMR::Array_Size_Kind"

  val HAMR__DEFAULT_BIT_WIDTH: String = "HAMR::Default_Bit_Width"
  val HAMR__DEFAULT_MAX_SEQUENCE_SIZE: String = "HAMR::Default_Sequence_Size"
  val HAMR__MAX_STRING_SIZE: String = "HAMR::Max_String_Size"

  val HAMR__BIT_CODEC_SPEC: String = "HAMR::Bit_Codec_Spec"
  val HAMR__BIT_CODEC_ENCODED: String = "HAMR::Bit_Codec_Encoded"
  val HAMR__BIT_CODEC_MAX_SIZE: String = "HAMR::Bit_Codec_Max_Size"
  val HAMR__BIT_CODEC_RAW_CONNECTIONS: String = "HAMR::Bit_Codec_Raw_Connections"
  val HAMR__MICROKIT_LANGUAGE: String = "HAMR::Microkit_Language"
  val HAMR__IMPLEMENTATION_LANGUAGE: String = "HAMR::Implementation_Language"

  // Provenance family: who supplies the realization of a type/component/port
  @enum object Provenances {
    "Model"
    "Platform_Provided"
    "Infrastructure"
  }

  val HAMR__TYPE_PROVENANCE: String = "HAMR::Type_Provenance"

  val HAMR__PORT_PROVENANCE: String = "HAMR::Port_Provenance"

  val HAMR__COMPONENT_PROVENANCE: String = "HAMR::Component_Provenance"

  // Escape hatch for the structural native-name convention of Platform_Provided elements
  val HAMR__NATIVE_NAME: String = "HAMR::Native_Name"

  // Returns the provenance of the element the given properties belong to, defaulting
  // to Model (i.e. codegen emits the realization) when the property is not present
  @pure def getProvenance(properties: ISZ[Property], key: String): Provenances.Type = {
    PropertyUtil.getDiscreetPropertyValue(properties, key) match {
      case Some(ValueProp("Platform_Provided")) => return Provenances.Platform_Provided
      case Some(ValueProp("Infrastructure")) => return Provenances.Infrastructure
      case _ => return Provenances.Model
    }
  }
}

object Hamr_Ros_Properties {
  @enum object NodeKind {
    "microRos"
    "ros2"
  }

  val HAMR_ROS__Ros_Node_Kind: String = "HAMR_ROS::Ros_Node_Kind"

  val HAMR_ROS__Ros_Namespace: String = "HAMR_ROS::Ros_Namespace"

  val HAMR_ROS__Ros_Topic_Name: String = "HAMR_ROS::Ros_Topic_Name"
}

object Hamr_Microkit_Properties {
  @enum object SchedulingType {
    "Domain_Scheduling"
    "MCS"
  }

  val HAMR_MICROKIT__SMC: String = "HAMR_Microkit::SMC"
  val HAMR_MICROKIT__PASSIVE: String = "HAMR_Microkit::Passive"

  val HAMR_MICROKIT__SCHEDULING: String = "HAMR_Microkit::Scheduling"

  @pure def getBoolValue(properties: ISZ[Property], key: String): Option[B] = {
    PropertyUtil.getDiscreetPropertyValue(properties, key) match {
      case Some(ValueProp(value)) =>
        if (value == "true") {
          return Some(T)
        }
        else if (value == "false") {
          return Some(F)
        } else {
          halt(s"Unexpected value: $value")
        }
      case Some(x) => halt(s"Unexpected: $x")
      case _ => return None()
    }
  }

  @pure def getSmc(properties: ISZ[Property]): Option[B] = {
    return getBoolValue(properties, HAMR_MICROKIT__SMC)
  }

  @pure def getPassive(properties: ISZ[Property]): Option[B] = {
    return getBoolValue(properties, HAMR_MICROKIT__PASSIVE)
  }
}

object CaseSchedulingProperties {

  @enum object PacingMethod {
    "Pacer"
    "SelfPacing"
  }

  val DOMAIN_MAPPING: String = "CASE_Scheduling::Domain_Mapping"
  val DOMAIN_ENTRY__COMPONENT: String = "CASE_Scheduling::Domain_Entry.Component"
  val DOMAIN_ENTRY__DOMAIN: String = "CASE_Scheduling::Domain_Entry.Domain"

  val DOMAIN: String = "CASE_Scheduling::Domain"
  val MAX_DOMAIN: String = "CASE_Scheduling::Max_Domain"
  val PACING_METHOD: String = "CASE_Scheduling::Pacing_Method"
  val SCHEDULE_SOURCE_TEXT: String = "CASE_Scheduling::Schedule_Source_Text"

}

object CasePropertiesProperties {
  val PROP__CASE_PROPERTIES__COMPONENT_LANGUAGE: String = "CASE_Properties::Component_Language"

  val PROP__CASE_PROPERTIES__OS: String = "CASE_Properties::OS"
}
