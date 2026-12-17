#ifndef NN_STATUS_H
#define NN_STATUS_H

/*
 * The statuses this library answers of its own, in the place a Win32 error
 * code goes.  Each is of the range an application owns (bit 29 of the code,
 * which no Windows call sets), so none is taken for an error the system
 * gave.  A call that makes another passes its status on, so one call's
 * status comes out of every call that makes it (nn_build_file_remove
 * answers NN_NODE_HELD, which nn_node_delete gives it), and two statuses
 * that shared a value would be taken for each other.  So every status is
 * defined here and nowhere else, each has a value of its own, and a new one
 * takes the next value after the last.  A test reads this header and fails
 * on a status that shares a value or is defined in another header.
 */

/* nn_slot_logon, for an account it logged on and will not give. */
#define NN_SLOT_OWN_ACCOUNT 0x20000001UL
#define NN_SLOT_ADMINISTRATOR 0x20000002UL
#define NN_SLOT_PRIVILEGED 0x20000003UL
#define NN_SLOT_INTEGRITY 0x20000004UL
#define NN_SLOT_GROUP 0x20000005UL

/* nn_build_file_replace and nn_build_file_remove, for a file that is not the
 * file this library wrote. */
#define NN_BUILD_NOT_STAGED_FILE 0x20000006UL

/* The calls on a node of nn_winfs.h, for one that was cancelled for waiting
 * too long on another process. */
#define NN_NODE_HELD 0x20000007UL

/* nn_slot_logon, for a token that is not at the Low integrity level once it
 * has been lowered there. */
#define NN_SLOT_NOT_LOW 0x20000008UL

/* nn_slot_logon, for a token that does not hold the group of its pool as a
 * mandatory, enabled group. */
#define NN_SLOT_LACKS_GROUP 0x20000009UL

#endif /* NN_STATUS_H */
