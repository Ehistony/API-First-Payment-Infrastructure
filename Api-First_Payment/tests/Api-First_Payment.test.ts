// Payment Infrastructure Tests using Vitest
import { describe, it, expect, beforeAll, beforeEach } from 'vitest';

// Mock Clarity contract interactions
const mockContract = {
  payments: new Map(),
  merchants: new Map(),
  balances: new Map(),
  currentTimestamp: 1000000,
  paymentCounter: 0,
  sequenceNumber: 0,
  platformFeeRate: 25, // 0.25%
  minPaymentAmount: 1000000,
  contractPaused: false,

  // Utility functions
  getNextTimestamp() {
    return ++this.currentTimestamp;
  },

  getNextSequence() {
    return ++this.sequenceNumber;
  },

  calculateFee(amount) {
    return Math.floor((amount * this.platformFeeRate) / 10000);
  },

  isMerchantActive(merchant) {
    const merchantData = this.merchants.get(merchant);
    return merchantData ? merchantData.active : false;
  },

  // Contract functions
  registerMerchant(merchant, apiKeyHash, webhookUrl, businessName) {
    if (this.merchants.has(merchant)) {
      throw new Error('Merchant already registered');
    }

    const registrationTime = this.getNextTimestamp();
    const sequence = this.getNextSequence();

    this.merchants.set(merchant, {
      active: true,
      registeredAt: registrationTime,
      apiKeyHash,
      webhookUrl,
      businessName,
      sequence
    });

    this.balances.set(merchant, {
      balance: 0,
      totalReceived: 0,
      paymentCount: 0
    });

    return {
      merchant,
      registeredAt: registrationTime,
      sequence
    };
  },

  createPayment(merchant, customer, amount, description, currency, expiresIn, metadata) {
    if (!this.isMerchantActive(merchant)) {
      throw new Error('Unauthorized merchant');
    }

    if (amount < this.minPaymentAmount) {
      throw new Error('Invalid amount');
    }

    if (customer === merchant) {
      throw new Error('Invalid recipient');
    }

    const paymentId = ++this.paymentCounter;
    const fee = this.calculateFee(amount);
    const createdTime = this.getNextTimestamp();
    const expiresTime = createdTime + expiresIn;
    const sequence = this.getNextSequence();

    const payment = {
      merchant,
      customer,
      amount,
      fee,
      status: 'pending',
      createdAt: createdTime,
      expiresAt: expiresTime,
      description,
      currency,
      metadata,
      sequence
    };

    this.payments.set(paymentId, payment);

    return {
      paymentId,
      amount,
      fee,
      createdAt: createdTime,
      expiresAt: expiresTime,
      sequence
    };
  },

  processPayment(paymentId, customer, methodType, processor, externalTxId) {
    const payment = this.payments.get(paymentId);
    if (!payment) {
      throw new Error('Payment not found');
    }

    if (payment.customer !== customer) {
      throw new Error('Unauthorized customer');
    }

    if (payment.status !== 'pending') {
      throw new Error('Payment already processed');
    }

    if (this.currentTimestamp > payment.expiresAt) {
      throw new Error('Payment expired');
    }

    // Update payment status
    payment.status = 'completed';
    this.payments.set(paymentId, payment);

    // Update merchant balance
    const merchantBalance = this.balances.get(payment.merchant);
    const netAmount = payment.amount - payment.fee;
    
    merchantBalance.balance += netAmount;
    merchantBalance.totalReceived += payment.amount;
    merchantBalance.paymentCount += 1;
    
    this.balances.set(payment.merchant, merchantBalance);

    return {
      paymentId,
      status: 'completed',
      processedAt: this.getNextTimestamp()
    };
  },

  withdrawFunds(merchant, amount) {
    const balance = this.balances.get(merchant);
    if (!balance) {
      throw new Error('Unauthorized merchant');
    }

    if (amount <= 0) {
      throw new Error('Invalid amount');
    }

    if (amount > balance.balance) {
      throw new Error('Insufficient balance');
    }

    balance.balance -= amount;
    this.balances.set(merchant, balance);

    return {
      withdrawn: amount,
      remainingBalance: balance.balance,
      processedAt: this.getNextTimestamp()
    };
  },

  getPayment(paymentId) {
    return this.payments.get(paymentId) || null;
  },

  getMerchantBalance(merchant) {
    return this.balances.get(merchant) || null;
  },

  advanceTime(units) {
    this.currentTimestamp += units;
    return this.currentTimestamp;
  },

  reset() {
    this.payments.clear();
    this.merchants.clear();
    this.balances.clear();
    this.currentTimestamp = 1000000;
    this.paymentCounter = 0;
    this.sequenceNumber = 0;
    this.platformFeeRate = 25;
    this.minPaymentAmount = 1000000;
    this.contractPaused = false;
  }
};

describe('Payment Infrastructure', () => {
  beforeEach(() => {
    mockContract.reset();
  });

  describe('Merchant Registration', () => {
    it('should register a new merchant successfully', () => {
      const merchant = 'merchant1';
      const apiKeyHash = 'hash123';
      const webhookUrl = 'https://merchant.com/webhook';
      const businessName = 'Test Business';

      const result = mockContract.registerMerchant(
        merchant, 
        apiKeyHash, 
        webhookUrl, 
        businessName
      );

      expect(result.merchant).toBe(merchant);
      expect(result.registeredAt).toBeGreaterThan(1000000);
      expect(result.sequence).toBe(1);
      expect(mockContract.isMerchantActive(merchant)).toBe(true);
    });

    it('should reject duplicate merchant registration', () => {
      const merchant = 'merchant1';
      
      mockContract.registerMerchant(merchant, 'hash1', 'url1', 'business1');
      
      expect(() => {
        mockContract.registerMerchant(merchant, 'hash2', 'url2', 'business2');
      }).toThrow('Merchant already registered');
    });
  });

  describe('Payment Creation', () => {
    beforeEach(() => {
      mockContract.registerMerchant('merchant1', 'hash123', 'webhook.com', 'Test Biz');
    });

    it('should create a payment successfully', () => {
      const result = mockContract.createPayment(
        'merchant1',
        'customer1', 
        2000000, // 2 STX
        'Test payment',
        'STX',
        1000, // expires in 1000 time units
        'metadata'
      );

      expect(result.paymentId).toBe(1);
      expect(result.amount).toBe(2000000);
      expect(result.fee).toBe(500); // 0.25% of 2000000
      expect(result.expiresAt).toBe(result.createdAt + 1000);
    });

    it('should reject payment from unauthorized merchant', () => {
      expect(() => {
        mockContract.createPayment(
          'unauthorized_merchant',
          'customer1',
          2000000,
          'Test payment',
          'STX',
          1000,
          'metadata'
        );
      }).toThrow('Unauthorized merchant');
    });

    it('should reject payment below minimum amount', () => {
      expect(() => {
        mockContract.createPayment(
          'merchant1',
          'customer1',
          500000, // Below 1 STX minimum
          'Test payment',
          'STX',
          1000,
          'metadata'
        );
      }).toThrow('Invalid amount');
    });

    it('should reject self-payment', () => {
      expect(() => {
        mockContract.createPayment(
          'merchant1',
          'merchant1', // Same as merchant
          2000000,
          'Test payment',
          'STX',
          1000,
          'metadata'
        );
      }).toThrow('Invalid recipient');
    });
  });

  describe('Payment Processing', () => {
    let paymentId;

    beforeEach(() => {
      mockContract.registerMerchant('merchant1', 'hash123', 'webhook.com', 'Test Biz');
      const result = mockContract.createPayment(
        'merchant1',
        'customer1',
        2000000,
        'Test payment',
        'STX',
        1000,
        'metadata'
      );
      paymentId = result.paymentId;
    });

    it('should process payment successfully', () => {
      const result = mockContract.processPayment(
        paymentId,
        'customer1',
        'credit_card',
        'stripe',
        'tx_123456'
      );

      expect(result.paymentId).toBe(paymentId);
      expect(result.status).toBe('completed');

      const payment = mockContract.getPayment(paymentId);
      expect(payment.status).toBe('completed');

      const merchantBalance = mockContract.getMerchantBalance('merchant1');
      expect(merchantBalance.balance).toBe(1999500); // 2000000 - 500 fee
      expect(merchantBalance.totalReceived).toBe(2000000);
      expect(merchantBalance.paymentCount).toBe(1);
    });

    it('should reject processing by wrong customer', () => {
      expect(() => {
        mockContract.processPayment(
          paymentId,
          'wrong_customer',
          'credit_card',
          'stripe',
          'tx_123456'
        );
      }).toThrow('Unauthorized customer');
    });

    it('should reject processing already completed payment', () => {
      mockContract.processPayment(paymentId, 'customer1', 'cc', 'stripe', 'tx1');
      
      expect(() => {
        mockContract.processPayment(paymentId, 'customer1', 'cc', 'stripe', 'tx2');
      }).toThrow('Payment already processed');
    });

    it('should reject expired payment', () => {
      // Advance time beyond expiration
      mockContract.advanceTime(2000);
      
      expect(() => {
        mockContract.processPayment(
          paymentId,
          'customer1',
          'credit_card',
          'stripe',
          'tx_123456'
        );
      }).toThrow('Payment expired');
    });
  });

  describe('Fund Withdrawal', () => {
    beforeEach(async () => {
      // Setup merchant with processed payment
      mockContract.registerMerchant('merchant1', 'hash123', 'webhook.com', 'Test Biz');
      const payment = mockContract.createPayment(
        'merchant1',
        'customer1',
        2000000,
        'Test payment',
        'STX',
        1000,
        'metadata'
      );
      mockContract.processPayment(payment.paymentId, 'customer1', 'cc', 'stripe', 'tx1');
    });

    it('should allow merchant to withdraw funds', () => {
      const result = mockContract.withdrawFunds('merchant1', 1000000);

      expect(result.withdrawn).toBe(1000000);
      expect(result.remainingBalance).toBe(999500);

      const balance = mockContract.getMerchantBalance('merchant1');
      expect(balance.balance).toBe(999500);
    });

    it('should reject withdrawal of more than available balance', () => {
      expect(() => {
        mockContract.withdrawFunds('merchant1', 5000000);
      }).toThrow('Insufficient balance');
    });

    it('should reject zero or negative withdrawal', () => {
      expect(() => {
        mockContract.withdrawFunds('merchant1', 0);
      }).toThrow('Invalid amount');
    });
  });

  describe('Fee Calculation', () => {
    it('should calculate fees correctly', () => {
      expect(mockContract.calculateFee(1000000)).toBe(250); // 0.25% of 1 STX
      expect(mockContract.calculateFee(2000000)).toBe(500); // 0.25% of 2 STX
      expect(mockContract.calculateFee(100000)).toBe(25);   // 0.25% of 0.1 STX
    });
  });

  describe('Time Management', () => {
    it('should advance time correctly', () => {
      const initialTime = mockContract.currentTimestamp;
      const newTime = mockContract.advanceTime(500);
      
      expect(newTime).toBe(initialTime + 500);
      expect(mockContract.currentTimestamp).toBe(newTime);
    });
  });

  describe('Integration Test', () => {
    it('should handle complete payment flow', () => {
      // 1. Register merchant
      const merchantResult = mockContract.registerMerchant(
        'merchant1', 
        'api_key_hash', 
        'https://webhook.url', 
        'Integration Test Business'
      );
      expect(merchantResult.merchant).toBe('merchant1');

      // 2. Create payment
      const paymentResult = mockContract.createPayment(
        'merchant1',
        'customer1',
        5000000, // 5 STX
        'Integration test payment',
        'STX',
        2000,
        '{"orderId": "12345"}'
      );
      expect(paymentResult.amount).toBe(5000000);
      expect(paymentResult.fee).toBe(1250); // 0.25%

      // 3. Process payment
      const processResult = mockContract.processPayment(
        paymentResult.paymentId,
        'customer1',
        'bank_transfer',
        'plaid',
        'bank_tx_789'
      );
      expect(processResult.status).toBe('completed');

      // 4. Check merchant balance
      const balance = mockContract.getMerchantBalance('merchant1');
      expect(balance.balance).toBe(4998750); // 5000000 - 1250 fee
      expect(balance.totalReceived).toBe(5000000);
      expect(balance.paymentCount).toBe(1);

      // 5. Withdraw funds
      const withdrawResult = mockContract.withdrawFunds('merchant1', 2000000);
      expect(withdrawResult.withdrawn).toBe(2000000);
      expect(withdrawResult.remainingBalance).toBe(2998750);

      // 6. Verify final state
      const finalBalance = mockContract.getMerchantBalance('merchant1');
      expect(finalBalance.balance).toBe(2998750);
    });
  });
});