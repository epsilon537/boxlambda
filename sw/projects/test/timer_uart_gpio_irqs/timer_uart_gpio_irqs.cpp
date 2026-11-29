#include "gpio.h"
#include "interrupts.h"
#include "mcycle.h"
#include "riscv-csr.h"
#include "timer.h"
#include "uart.h"
#include <assert.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define IRQ_LATENCY_AND_JITTER_MARGIN 20

#ifdef __cplusplus
extern "C" {
#endif

//_init is executed by picolibc startup code before main().
void _init(void) {
  mcycle_start();
  disable_all_irqs();
  mtimer_disable_raw_time_cmp(); // do this to prevent the timer interrupt from
                                 // firing before we are ready.
}

//_exit is executed by the picolibc exit function.
// An implementation has to be provided to be able to user assert().
void _exit(int status) {
  while (1)
    ;
}

#ifdef __cplusplus
}
#endif

volatile int timer_irq_fired = 0;
volatile int uart_rx_irq_fired = 0;
volatile int uart_rx_fifo_irq_fired = 0;
volatile int uart_tx_fifo_empty_fired = 0;
volatile int uart_tx_fifo_half_empty_fired = 0;
volatile int gpio_irq_fired = 0;

void _gpio_irq_handler(void) {
  uint32_t isr = gpio_get_irq_status();

  // Clear interrupt(s)
  gpio_irq_ack(isr);

  gpio_irq_fired = 1;

  /* Confirm that CSR indicates we're in IRQ mode.*/
  assert(csr_read_irqmode());

  // Check pins 8-11. Drive pins 0-3.
  for (uint8_t ii = 0; ii < 4; ii++) {
    uint8_t in_pin = ii + 8;
    uint8_t out_pin = ii;

    if (isr & (1 << in_pin)) {
      int pin_ptrig = gpio_get_ptrig_pin(in_pin);

      // Now trigger on opposite edge
      gpio_set_ptrig_pin(in_pin, pin_ptrig ? 0 : 1);

      // Make output (led) track input
      gpio_set_pin_value(out_pin, pin_ptrig);
    }
  }

  // Return from interrupt
  __asm__ volatile("mret \n");
}

void _uart_irq_handler(void) {
  uint32_t ien = uart_get_ien();
  uint32_t isr = uart_get_isr();

  if (isr & ien & UART_ISR_RX_DATA_AVL_MASK) {
    uart_irq_ack(UART_ISR_RX_DATA_AVL_MASK);
    uart_rx_irq_fired = 1;
  }

  if (isr & ien & UART_ISR_RX_FIFO_HALF_FULL_MASK) {
    uart_irq_ack(UART_ISR_RX_FIFO_HALF_FULL_MASK);
    uart_rx_fifo_irq_fired = 1;
  }

  if (isr & ien & UART_ISR_TX_FIFO_EMPTY_MASK) {
    uart_irq_ack(UART_ISR_TX_FIFO_EMPTY_MASK);
    uart_tx_fifo_empty_fired = 1;
  }

  if (isr & ien & UART_ISR_TX_FIFO_HALF_EMPTY_MASK) {
    uart_irq_ack(UART_ISR_TX_FIFO_HALF_EMPTY_MASK);
    uart_tx_fifo_half_empty_fired = 1;
  }

  /* Confirm that CSR indicates we're in IRQ mode.*/
  assert(csr_read_irqmode());

  // Return from interrupt
  __asm__ volatile("mret \n");
}

volatile uint32_t timer_irq_expected_at = 0;
volatile uint32_t mtime_after_irq_jitter_removal = 0;

void _timer_irq_handler(void) {
  /* MTIMER_BLK_UNTIL acts as an IRQ jitter absorber: _timer_irq_handler is
   * entered slightly */
  /* before the expected time, with a bit of uncertainty due to IRQ jitter. */
  /* MTIMER_BLK_UNTIL then blocks the system for a few more cycles, until we
   * exactly reach the expected time. */
  MTIMER_BLK_UNTIL(timer_irq_expected_at -
                   1); // Block until 1 clock cycle before the expected time.
  mtime_after_irq_jitter_removal =
      MTIMER_GET_RAW_MTIME_LOW(); // Retrieve the mtime value.

  // Stop the timer. If we don't stop it, or move into the future, the IRQ will
  // keep on firing.
  mtimer_disable_raw_time_cmp();
  timer_irq_fired = 1;

  /* Confirm that CSR indicates we're in IRQ mode.*/
  assert(csr_read_irqmode());

  // Return from interrupt
  __asm__ volatile("mret \n");
}

int main(void) {
  // Switches
  gpio_init();
  gpio_set_direction(0x0000000F); // 4 outputs, 20 inputs

  printf("Enabling Ibex IRQs\n");
  enable_global_irq();
  enable_irq(IRQ_ID_TIMER);
  enable_irq(IRQ_ID_UART);
  enable_irq(IRQ_ID_GPIO);

  /* Confirm that CSR indicates we're not in IRQ mode.*/
  assert(csr_read_irqmode() == 0);

  //----------------------------------------------
  printf("Setting timer...\n");

  timer_irq_fired = 0;
  mtimer_set_raw_time_cmp(5000); // Fire IRQ in 5000 ticks.
  // Timer IRQ firing time + irq jitter absorption margin
  timer_irq_expected_at =
      MTIMER_GET_RAW_TIMECMP_LOW() + IRQ_LATENCY_AND_JITTER_MARGIN;
  printf("Timer IRQ expected at: %d\n", timer_irq_expected_at);

  while (timer_irq_fired == 0)
    ; // Wait for it.

  /* Confirm that CSR indicates we're in IRQ mode.*/
  assert(csr_read_irqmode() == 0);

  printf("Timer ISR after IRQ jitter removal started at: %d\n",
         mtime_after_irq_jitter_removal);

  if (mtime_after_irq_jitter_removal != timer_irq_expected_at) {
    printf("Test failed.\n");
    return -1;
  }

  // Let's do it again.
  timer_irq_fired = 0;
  mtimer_set_raw_time_cmp(5000); // Fire IRQ in 5000 ticks.
  // Timer IRQ firing time + irq jitter absorption margin
  timer_irq_expected_at =
      MTIMER_GET_RAW_TIMECMP_LOW() + IRQ_LATENCY_AND_JITTER_MARGIN;
  printf("Timer IRQ expected at: %d\n", timer_irq_expected_at);

  while (timer_irq_fired == 0)
    ; // Wait for it.
  printf("Timer ISR after IRQ jitter removal started at: %d\n",
         mtime_after_irq_jitter_removal);

  if (mtime_after_irq_jitter_removal != timer_irq_expected_at) {
    printf("Test failed.\n");
    return -1;
  }

  /* Confirm that CSR indicates we're in IRQ mode.*/
  assert(csr_read_irqmode() == 0);

  disable_irq(IRQ_ID_TIMER);

  printf("Timer Test Successful.\n");

  //----------------------------------------------

  printf("Testing UART TX IRQs...\n");

  printf("Current time: %d\n", MTIMER_GET_RAW_MTIME_LOW());
  // This is enough to fill the UART TX FIFO more than halfway.
  uart_tx_string("0123456789012345678901234567890123456789012345678901234567890"
                 "12345678901234567890123456789\n");

  // Clear any pending Tx interrupts before enabling them in the UART core.
  uart_irq_ack(UART_ISR_TX_FIFO_EMPTY_MASK);
  uart_irq_ack(UART_ISR_TX_FIFO_HALF_EMPTY_MASK);
  uart_irq_en(UART_ISR_TX_FIFO_EMPTY_MASK);
  uart_irq_en(UART_ISR_TX_FIFO_HALF_EMPTY_MASK);

  while (!uart_tx_fifo_half_empty_fired)
    ; // Wait until half empty
  // At this point we shouldn't be completely empty yet.
  assert(!uart_tx_fifo_empty_fired);

  /* Confirm that CSR indicates we're in IRQ mode.*/
  assert(csr_read_irqmode() == 0);

  while (!uart_tx_fifo_empty_fired)
    ; // Wait until completely empty.
  // Disable UART TX IRQs again.
  uart_irq_dis(UART_ISR_TX_FIFO_EMPTY_MASK);
  uart_irq_dis(UART_ISR_TX_FIFO_HALF_EMPTY_MASK);

  printf("UART TX IRQ test successful.\n");

  //----------------------------------------------

  printf("Testing UART RX IRQs...\n");

  // Clear any pending IRQs in the UART core, then enable receive IRQs.
  uart_irq_ack(UART_ISR_RX_DATA_AVL_MASK);
  uart_irq_ack(UART_ISR_RX_FIFO_HALF_FULL_MASK);
  uart_irq_en(UART_ISR_RX_DATA_AVL_MASK);
  uart_irq_en(UART_ISR_RX_FIFO_HALF_FULL_MASK);

  int uart_rx_irq_count = 0;
  int uart_rx_fifo_irq_count = 0;
  int done = 0;
  char rxc = 0; // Receive character.

  printf("Please enter a character.\n");

  while (!done) {
    // The test bench will insert some characters into the UART.
    if (uart_rx_irq_fired) {
      /* Confirm that CSR indicates we're in IRQ mode.*/
      assert(csr_read_irqmode() == 0);

      printf("UART RX IRQ received.\n");
      uart_rx_irq_fired = 0;

      rxc = getc(stdin); // Pull the received character out of the FIFO.
      printf("Received character: %c\n", rxc);

      ++uart_rx_irq_count;
      if (uart_rx_irq_count == 2) {
        uart_irq_dis(UART_ISR_RX_DATA_AVL_MASK);
        done = 1;
      } else {
        printf("Please enter another character.\n");
      }
    }
  }

  done = 0;

  printf("Please enter 64 characters. They will be echoed when all 64 "
         "characters are received.\n");

  while (!done) {
    // Fires when the RX FIFO is half full.
    if (uart_rx_fifo_irq_fired) {
      /* Confirm that CSR indicates we're in IRQ mode.*/
      assert(csr_read_irqmode() == 0);

      printf("UART RX FIFO IRQ received.\n");
      uart_rx_fifo_irq_fired = 0;
      ++uart_rx_fifo_irq_count;
      if (uart_rx_fifo_irq_count == 2) {
        uart_irq_dis(UART_ISR_RX_FIFO_HALF_FULL_MASK);
      }

      // Pull the received characters out of the FIFO.
      while (uart_rx_ready()) {
        rxc = uart_rx();
        printf("Received character: %c\n", rxc);
      }

      // When the interrupt is received twice, this test phase is done.
      if (uart_rx_fifo_irq_count == 2) {
        printf("UART RX IRQ Test Successful.\n");
        done = 1;
      } else {
        printf("Please enter 8 characters again. They will be echoed when all "
               "8 characters are received.\n");
      }
    }
  }

  //----------------------------------------------

  printf("Testing GPIO IRQs...\n");

  // Enable GPIO IRQs on pins 8-11 (buttons) positive edge
  gpio_irq_enable(0xf00, 0xf00);

  printf("Push some buttons. The LEDS should track the button "
         "presses/releases.\n");

  while (1) {
    if (gpio_irq_fired) {
      /* Confirm that CSR indicates we're in IRQ mode.*/
      assert(csr_read_irqmode() == 0);

      printf("GPIO IRQ received.\n");
      gpio_irq_fired = 0;
    }
  }

  return 0;
}
