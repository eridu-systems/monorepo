// Sends bytes with a file descriptor beside them, over a connected Unix socket: network's sendBufMsg wants an address, which such a socket refuses.
#include <string.h>
#include <sys/socket.h>

ssize_t computer_send_descriptor(int socket, void *bytes, size_t size, int descriptor) {
  union { struct cmsghdr align; char room[CMSG_SPACE(sizeof(int))]; } control = {0};
  struct iovec piece = {bytes, size};
  struct msghdr message = {.msg_iov = &piece, .msg_iovlen = 1, .msg_control = control.room, .msg_controllen = sizeof control.room};
  struct cmsghdr *header = CMSG_FIRSTHDR(&message);
  header->cmsg_level = SOL_SOCKET;
  header->cmsg_type = SCM_RIGHTS;
  header->cmsg_len = CMSG_LEN(sizeof(int));
  memcpy(CMSG_DATA(header), &descriptor, sizeof(int));
  return sendmsg(socket, &message, MSG_NOSIGNAL);
}
